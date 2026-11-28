import { afterEach, describe, expect, it } from 'vitest';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';
import * as http from 'node:http';
import { startServe, type ServeOptions } from '../src/serve/server.js';
import type { LLMBackend } from '../src/types.js';

const resources: Array<Awaited<ReturnType<typeof startServe>>> = [];
const directories: string[] = [];
afterEach(async () => {
  for (const serve of resources.splice(0)) await serve.close();
  for (const dir of directories.splice(0)) await fs.rm(dir, { recursive: true, force: true });
});
const SOURCE = `
uppercase(Text, Upper) :- string_upper(Text, Upper).
no_result(_) :- fail.
wait_input(Result) :- input("Your name?", Result).
intake(Result) :- form(_{title:"Name",fields:[_{name:name,type:string,required:true}]},F), await_form(F, C), close_form(F), get_dict(values,C,V), get_dict(name,V,Result).
launch(Result) :- spawn(background, P), term_string(P, Result).
background :- output("background-start"), receive(_).
shell(_{kind:agent,system:"Concise helper",host_tools:[],tools:[],workflows:[
 _{name:"Uppercase",goal:"uppercase",inputs:[_{name:"Text",type:string}],outputs:[_{name:"Upper",type:string}]},
 _{name:"Fail",goal:"no_result",inputs:[],outputs:[_{name:"Result",type:string}]},
 _{name:"Input",goal:"wait_input",inputs:[],outputs:[_{name:"Result",type:string}]},
 _{name:"Form",goal:"intake",inputs:[],outputs:[_{name:"Result",type:string}]},
 _{name:"Launch",goal:"launch",inputs:[],outputs:[_{name:"Result",type:string}]}
],welcome:"Welcome"}).`;
async function setup(extra: Partial<ServeOptions> = {}, source = SOURCE) {
  const workspace = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-serve-http-')); directories.push(workspace);
  await fs.writeFile(path.join(workspace, 'harness.dml'), source);
  const serve = await startServe({ workspace, file: 'harness.dml', port: 0, model: 'test', provider: 'openai', backend: { complete: async () => ({ text: 'Hello from Work', usage: { inputTokens: 2, outputTokens: 3, totalTokens: 5 } }) }, ...extra });
  resources.push(serve);
  const request = async (route: string, body?: unknown, method = body === undefined ? 'GET' : 'POST') => {
    const response = await fetch(serve.url + '/api/' + route, { method, headers: { authorization: `Bearer ${serve.token}`, ...(body === undefined ? {} : { 'content-type': 'application/json' }) }, body: body === undefined ? undefined : JSON.stringify(body) });
    return { status: response.status, value: await response.json() as any };
  };
  const id = (await request('sessions')).value.sessions[0].id as string;
  return { workspace, serve, request, id };
}
async function until<T>(read: () => Promise<T>, predicate: (value: T) => boolean, timeout = 15000): Promise<T> {
  const end = Date.now() + timeout;
  while (Date.now() < end) { const value = await read(); if (predicate(value)) return value; await new Promise(resolve => setTimeout(resolve, 50)); }
  throw new Error('Timed out waiting for server state');
}
describe('Work HTTP server (requires npm run build for workers)', () => {
  it('serves a bundled UI, validates auth/Origin and runs typed Work without assistant calls', async () => {
    let calls = 0;
    const { serve, request, id, workspace } = await setup({ backend: { complete: async () => { calls++; return { text: 'Hi' }; } } });
    const ui = await fetch(serve.url); expect(await ui.text()).toContain('DeepClause Harness');
    expect((await fetch(serve.url + '/app.js')).status).toBe(200);
    expect((await fetch(serve.url + '/api/sessions')).status).toBe(401);
    const badHostStatus = await new Promise<number | undefined>(resolve => { http.get(serve.url + '/api/sessions', { headers: { host: 'evil.example', authorization: `Bearer ${serve.token}` } }, response => { response.resume(); resolve(response.statusCode); }); });
    expect(badHostStatus).toBe(403);
    expect((await request('sessions', { title: 'x'.repeat(300000) })).status).toBe(413);
    expect((await fetch(serve.url + '/api/sessions', { headers: { authorization: `Bearer ${serve.token}`, origin: 'https://evil.example' } })).status).toBe(403);
    const spec = (await request('harness')).value; expect(spec.shell.system).toBeUndefined(); expect(spec.snapshot).toBeUndefined();
    expect((await request(`sessions/${id}/operations`, { kind: 'query', goal: 'halt' })).status).toBe(400);
    expect((await request(`sessions/${id}/operations`, { kind: 'workflow', name: 'Uppercase', inputs: {} })).status).toBe(409);
    expect((await request(`sessions/${id}/operations`, { kind: 'workflow', name: 'Uppercase', inputs: { Text: 'héllo' } })).status).toBe(202);
    await until(() => request(`sessions/${id}`), response => !response.value.operation);
    const history = (await request(`events/history?sessionId=${id}`)).value.events;
    const result = history.find((record: any) => record.payload.type === 'workflow_result').payload.workflow.result;
    expect(result).toMatchObject({ ok: true, outputs: { Upper: 'HÉLLO' } }); expect(calls).toBe(0);
    expect((await request(`sessions/${id}/trace`)).value.entries.length).toBeGreaterThan(0);
    await expect(fs.stat(path.join(workspace, '.deepclause'))).rejects.toThrow();
    expect(await fs.readFile(path.join(serve.stateDir, 'events.jsonl'), 'utf8')).toContain('workflow_result');
  }, 40000);

  it('keeps independent sessions and background processes alive after operations and disconnects', async () => {
    const { request, id, serve } = await setup();
    const other = (await request('sessions', { title: 'Other' })).value.id;
    await request(`sessions/${id}/operations`, { kind: 'workflow', name: 'Launch', inputs: {} });
    const processes = await until(() => request(`sessions/${id}/processes`), response => response.value.some((process: any) => process.processId));
    const process = processes.value[0];
    const processEvents = (await until(() => request(`events/history?sessionId=${id}&processId=${process.processId}`), response => response.value.events.some((record: any) => record.payload.content?.includes('background-start')))).value.events;
    expect(processEvents.find((record: any) => record.kind === 'process_registered').seq).toBeLessThan(processEvents.find((record: any) => record.payload.content?.includes('background-start')).seq);
    await until(() => request(`events/history?sessionId=${id}&processId=${process.processId}`), response => response.value.events.some((record: any) => record.payload.content?.includes('background-start')));
    const registry = JSON.parse(await fs.readFile(path.join(serve.stateDir, 'sessions', id, 'processes.json'), 'utf8'));
    expect(registry.processes[0]).toMatchObject({ id: process.processId, desiredState: 'running', launch: { goal: 'background' } });
    expect(registry.processes[0].attempt.id).toBeTruthy();
    await request(`sessions/${other}/operations`, { kind: 'workflow', name: 'Uppercase', inputs: { Text: 'other' } });
    await until(() => request(`sessions/${other}`), response => !response.value.operation);
    expect((await request(`sessions/${id}/processes`)).value.some((item: any) => !['done', 'killed', 'crashed'].includes(item.state))).toBe(true);
    expect((await request(`sessions/${other}/processes/${process.processId}/stop`, {})).status).not.toBe(200);
    expect((await request(`sessions/${id}/processes/${process.processId}/trace`)).value.entries.length).toBeGreaterThan(0);
    await request(`sessions/${id}/processes/${process.processId}/stop`, {});
    const saved = JSON.parse(await fs.readFile(path.join(serve.stateDir, 'sessions', id, 'processes.json'), 'utf8'));
    expect(saved.processes[0].desiredState).toBe('stopped');
    expect((await request(`sessions/${other}`)).value.state).toBe('ready');
  }, 60000);

  it.each([false, true])('enables real bash for DML, children and assistant tools with sandbox=%s, with an opt-out', async sandbox => {
    let calls = 0;
    const source = (sandbox ? ':- require_sandbox.\n' : '') + SOURCE.replace('host_tools:[]', 'host_tools:[bash]')
      .replace('uppercase(Text, Upper) :- string_upper(Text, Upper).', `uppercase(Text, Upper) :- string_upper(Text, Upper). shell_command(Text) :- exec(bash(command:"${sandbox ? 'test -f /etc/alpine-release && ' : ''}printf manual-bash"), R), get_dict(stdout,R,Text).`)
      .replace('background :- output("background-start"), receive(_).', 'background :- exec(bash(command:"printf background-bash > background.txt"),_), output("background-start"), receive(_).')
      .replace('_{name:"Uppercase",goal:', '_{name:"Shell",goal:"shell_command",inputs:[],outputs:[_{name:"Text",type:string}]}, _{name:"Uppercase",goal:');
    const { serve, request, id, workspace } = await setup({ sandbox, requireSandbox: sandbox, backend: { complete: async request => {
      expect(request.tools?.some(tool => tool.name === 'bash')).toBe(true);
      if (sandbox) expect(request.tools?.find(tool => tool.name === 'bash')?.description).toContain('AgentVM');
      expect(request.tools?.some(tool => ['define', 'execute', 'reference'].includes(tool.name))).toBe(false);
      return ++calls === 1 ? { text: '', toolCalls: [{ id: 'bash-call', name: 'bash', arguments: { command: 'printf assistant-bash > assistant.txt' } }] } : { text: 'Bash completed.' };
    } } }, source);
    expect((await request('harness')).value.capabilities.tools).toEqual(['bash']);
    if (sandbox) expect((await request('harness')).value.capabilities).toMatchObject({ sandbox: true, executionBackend: 'agentvm' });
    await request(`sessions/${id}/operations`, { kind: 'workflow', name: 'Shell', inputs: {} });
    await until(() => request(`sessions/${id}`), result => !result.value.operation);
    const events = (await request(`events/history?sessionId=${id}`)).value.events;
    expect(events.find((event: any) => event.payload.type === 'workflow_result').payload.workflow.result).toMatchObject({ ok: true, outputs: { Text: 'manual-bash' } });
    expect(calls).toBe(0);
    await request(`sessions/${id}/operations`, { kind: 'workflow', name: 'Launch', inputs: {} });
    await until(() => fs.readFile(path.join(workspace, 'background.txt'), 'utf8').catch(() => ''), text => text === 'background-bash');
    if (sandbox) {
      const registry = JSON.parse(await fs.readFile(path.join(serve.stateDir, 'sessions', id, 'processes.json'), 'utf8'));
      expect(registry.processes[0].launch.policy.executionBackend).toBe('agentvm');
    }
    await until(() => request(`sessions/${id}`), result => !result.value.operation);
    await request(`sessions/${id}/operations`, { kind: 'chat', text: 'Run bash.' });
    await until(() => request(`sessions/${id}`), result => !result.value.operation);
    expect(await fs.readFile(path.join(workspace, 'assistant.txt'), 'utf8')).toBe('assistant-bash'); expect(calls).toBe(2);
    const disabled = await setup({ sandbox, requireSandbox: sandbox, tools: [], backend: { complete: async request => { expect(request.tools?.some(tool => tool.name === 'bash')).toBe(false); return { text: 'Bash unavailable.' }; } } }, source);
    expect((await disabled.request('harness')).value.capabilities.tools).toEqual([]);
    await disabled.request(`sessions/${disabled.id}/operations`, { kind: 'workflow', name: 'Shell', inputs: {} });
    await until(() => disabled.request(`sessions/${disabled.id}`), result => !result.value.operation);
    const disabledEvents = (await disabled.request(`events/history?sessionId=${disabled.id}`)).value.events;
    expect(disabledEvents.find((event: any) => event.payload.type === 'workflow_result').payload.workflow.result.ok).toBe(false);
    await disabled.request(`sessions/${disabled.id}/operations`, { kind: 'chat', text: 'Run bash.' });
    await until(() => disabled.request(`sessions/${disabled.id}`), result => !result.value.operation);
  }, 60000);

  it('attributes process model usage and propagates process cancellation to model requests', async () => {
    let abortObserved = false;
    let modelStarted = false;
    let calls = 0;
    const backend: LLMBackend = { complete: request => {
      if (++calls === 1) return Promise.resolve({ text: 'ready', usage: { inputTokens: 2, outputTokens: 3, totalTokens: 5 } });
      modelStarted = true;
      return new Promise((_resolve, reject) => request.signal?.addEventListener('abort', () => { abortObserved = true; reject(new Error('cancelled')); }, { once: true }));
    } };
    const source = SOURCE.replace('background :- output("background-start"), receive(_).', 'background :- llm("Process model call", _), receive(_).');
    const { request, id } = await setup({ backend }, source);
    await request(`sessions/${id}/operations`, { kind: 'workflow', name: 'Launch', inputs: {} });
    await until(() => request(`sessions/${id}/processes`), result => result.value.some((process: any) => process.usage?.totalTokens === 5));
    await until(() => request(`sessions/${id}`), result => !result.value.operation);
    await request(`sessions/${id}/operations`, { kind: 'workflow', name: 'Launch', inputs: {} });
    const processes = await until(() => request(`sessions/${id}/processes`), result => modelStarted && result.value.length === 2);
    await request(`sessions/${id}/processes/${processes.value[1].processId}/stop`, {});
    await until(async () => abortObserved, Boolean);
    expect((await request(`sessions/${id}`)).value.state).toBe('ready');
  }, 40000);

  it('handles input/forms, rejects stale revisions and serializes foreground operations', async () => {
    const { request, id } = await setup();
    await request(`sessions/${id}/operations`, { kind: 'workflow', name: 'Input', inputs: {} });
    const pending = await until(() => request(`sessions/${id}`), response => response.value.inputs.length > 0);
    expect((await request(`sessions/${id}/operations`, { kind: 'chat', text: 'overlap' })).status).toBe(409);
    await request(`sessions/${id}/inputs/${pending.value.inputs[0].id}`, { answer: 'Ada' });
    await until(() => request(`sessions/${id}`), response => !response.value.operation);
    await request(`sessions/${id}/operations`, { kind: 'workflow', name: 'Form', inputs: {} });
    const active = await until(() => request(`sessions/${id}`), response => response.value.forms.length > 0);
    const form = active.value.forms[0];
    expect((await request(`sessions/${id}/forms/${form.formId}`, { action: 'submit', revision: form.revision - 1, values: { name: 'Ada' } })).status).toBe(409);
    expect((await request(`sessions/${id}/forms/${form.formId}`, { action: 'submit', revision: form.revision, values: {} })).status).toBe(409);
    expect((await request(`sessions/${id}/forms/${form.formId}`, { action: 'submit', revision: form.revision, values: { name: 'Ada' } })).status).toBe(200);
    await until(() => request(`sessions/${id}`), response => !response.value.operation);
  }, 40000);

  it('uses the Work assistant and makes cached diagrams on an independent snapshot', async () => {
    const requests: unknown[] = [];
    const backend: LLMBackend = { complete: async request => { requests.push(request); return { text: request.messages.some(message => message.content.includes('Mermaid')) ? '```mermaid\nflowchart TD\n A[Start] --> B[Done]\n```' : 'Hello', usage: { inputTokens: 1, outputTokens: 1, totalTokens: 2 } }; } };
    const { request, id } = await setup({ backend });
    await request(`sessions/${id}/operations`, { kind: 'chat', text: 'hello' });
    await until(() => request(`sessions/${id}`), response => !response.value.operation);
    expect(JSON.stringify(requests)).toContain('Work mode'); expect(JSON.stringify(requests)).not.toContain('begin_turn');
    expect((await request(`sessions/${id}/diagrams`, { entry: 'uppercase' })).status).toBe(202);
    const result = await until(() => request(`events/history?sessionId=${id}`), response => response.value.events.some((event: any) => ['diagram_finished', 'diagram_failed'].includes(event.kind)), 30000);
    const diagram = result.value.events.find((event: any) => event.kind === 'diagram_finished');
    expect(diagram.payload.artifactId).toBeTruthy(); expect(diagram.payload.svg).toBeUndefined();
    expect((await request(`diagrams/${diagram.payload.artifactId}`)).value.svg).toContain('<svg');
    expect((await request(`sessions/${id}/diagrams`, { entry: 'uppercase' })).value.cached).toBe(true);
  }, 60000);

  it('hard-stops an uncooperative root without blocking HTTP or another session', async () => {
    const source = SOURCE.replace('uppercase(Text, Upper) :- string_upper(Text, Upper).', 'uppercase(Text, Upper) :- string_upper(Text, Upper). spin :- repeat, fail.')
      .replace('_{name:"Uppercase",goal:', '_{name:"Spin",goal:"spin",inputs:[],outputs:[]}, _{name:"Uppercase",goal:');
    const { request, id } = await setup({ gasLimit: -1 }, source);
    const other = (await request('sessions', {})).value.id;
    const started = await request(`sessions/${id}/operations`, { kind: 'workflow', name: 'Spin', inputs: {} });
    await new Promise(resolve => setTimeout(resolve, 200));
    expect((await request(`sessions/${other}/operations`, { kind: 'workflow', name: 'Uppercase', inputs: { Text: 'responsive' } })).status).toBe(202);
    await until(() => request(`sessions/${other}`), result => !result.value.operation);
    expect((await request(`sessions/${id}/cancel`, { operationId: started.value.operationId })).status).toBe(200);
    const stopped = await until(() => request(`sessions/${id}`), result => !result.value.operation, 6000);
    expect(stopped.value.state).toBe('interrupted');
    expect((await request(`sessions/${other}`)).value.state).toBe('ready');
  }, 40000);

  it('replays SSE without duplicates and does not cancel on disconnect', async () => {
    const { request, id, serve } = await setup();
    const controller = new AbortController();
    const response = await fetch(serve.url + '/api/events?after=0', { headers: { authorization: `Bearer ${serve.token}` }, signal: controller.signal });
    expect(response.headers.get('content-type')).toBe('text/event-stream');
    const reader = response.body!.getReader();
    const first = await reader.read(); expect(new TextDecoder().decode(first.value)).toContain('session_created');
    controller.abort(); await reader.cancel().catch(() => undefined);
    const start = await request(`sessions/${id}/operations`, { kind: 'workflow', name: 'Input', inputs: {} });
    await until(() => request(`sessions/${id}`), result => result.value.inputs.length > 0);
    expect((await request(`sessions/${id}`)).value.operation.id).toBe(start.value.operationId);
    expect((await request(`sessions/${id}/cancel`, { operationId: start.value.operationId })).status).toBe(200);
    await until(() => request(`sessions/${id}`), result => !result.value.operation);
    expect((await request(`sessions/${id}`)).value.inputs).toEqual([]);
    const after = serve.journal.sequence;
    await request(`sessions/${id}`, { title: 'Renamed' }, 'PATCH');
    const nextController = new AbortController();
    const next = await fetch(serve.url + `/api/events?after=${after}`, { headers: { authorization: `Bearer ${serve.token}` }, signal: nextController.signal });
    const nextReader = next.body!.getReader();
    const text = new TextDecoder().decode((await nextReader.read()).value);
    expect(text).toContain('session_updated'); expect(text).not.toContain('session_created');
    nextController.abort(); await nextReader.cancel().catch(() => undefined);
  }, 40000);

  it('pins new sessions, bounds session count, and rejects file symlink escape before execution', async () => {
    const fileSource = SOURCE.replace('uppercase(Text, Upper) :- string_upper(Text, Upper).', 'uppercase(Text, Upper) :- string_upper(Text, Upper). file_echo(File, File).')
      .replace('_{name:"Uppercase",goal:', '_{name:"File",goal:"file_echo",inputs:[_{name:"File",type:file}],outputs:[_{name:"Result",type:string}]}, _{name:"Uppercase",goal:');
    const { request, id, workspace } = await setup({ maxSessions: 2 }, fileSource);
    await fs.writeFile(path.join(workspace, 'harness.dml'), 'broken source');
    const other = (await request('sessions', {})).value.id;
    expect((await request('sessions', {})).status).toBe(429);
    await request(`sessions/${other}/operations`, { kind: 'workflow', name: 'Uppercase', inputs: { Text: 'pinned' } });
    await until(() => request(`sessions/${other}`), result => !result.value.operation);
    expect(JSON.stringify((await request(`events/history?sessionId=${other}`)).value)).toContain('PINNED');
    const outside = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-serve-outside-')); directories.push(outside);
    await fs.writeFile(path.join(outside, 'secret.txt'), 'never read');
    await fs.symlink(path.join(outside, 'secret.txt'), path.join(workspace, 'link.txt'));
    await request(`sessions/${id}/operations`, { kind: 'workflow', name: 'File', inputs: { File: 'link.txt' } });
    await until(() => request(`sessions/${id}`), result => !result.value.operation);
    const history = (await request(`events/history?sessionId=${id}`)).value.events;
    expect(history.find((event: any) => event.payload.type === 'workflow_result').payload.workflow.result).toMatchObject({ ok: false, status: 'failed' });
    expect(JSON.stringify(history)).toContain('symlink'); expect(JSON.stringify(history)).not.toContain('never read');
  }, 40000);

  it('binds a distinct IP and port while validating the configured public origin', async () => {
    const workspace = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-serve-bind-')); directories.push(workspace);
    await fs.writeFile(path.join(workspace, 'harness.dml'), SOURCE);
    const serve = await startServe({ workspace, file: 'harness.dml', host: '127.0.0.2', port: 0, publicUrl: 'http://work.example.test:9091', token: 'test-binding-secret-'.repeat(3), model: 'test', provider: 'openai', backend: { complete: async () => ({ text: '' }) } }); resources.push(serve);
    expect(serve.address.address).toBe('127.0.0.2'); expect(serve.address.port).toBeGreaterThan(0);
    const result = await new Promise<{ status?: number; body: any }>((resolve, reject) => {
      http.get({ hostname: serve.address.address, port: serve.address.port, path: '/api/harness', headers: { host: 'work.example.test:9091', origin: 'http://work.example.test:9091', authorization: `Bearer ${serve.token}` } }, response => {
        let text = ''; response.on('data', chunk => { text += chunk; }); response.on('end', () => resolve({ status: response.statusCode, body: JSON.parse(text) }));
      }).on('error', reject);
    });
    expect(result.status).toBe(200); expect(result.body.harness).toBe('harness');
  }, 40000);

  it('rejects empty/weak tokens, non-loopback defaults and invalid redaction patterns before launch', async () => {
    await expect(setup({ token: '' })).rejects.toThrow('24');
    await expect(setup({ token: 'short' })).rejects.toThrow('24');
    await expect(setup({ host: '0.0.0.0' })).rejects.toThrow('explicit token');
    await expect(setup({ host: '0.0.0.0', token: 'x'.repeat(32) })).rejects.toThrow('public-url');
    await expect(setup({ redactions: ['['] })).rejects.toThrow();
  });

  it('rejects missing shells and traversal, and restores only read-only history after restart', async () => {
    await expect(setup({}, 'helper.')).rejects.toThrow('shell');
    const { request, id, serve, workspace } = await setup();
    await request(`sessions/${id}/operations`, { kind: 'workflow', name: 'Uppercase', inputs: { Text: 'saved' } });
    await until(() => request(`sessions/${id}`), response => !response.value.operation);
    await request(`sessions/${id}/operations`, { kind: 'workflow', name: 'Launch', inputs: {} });
    await until(() => request(`sessions/${id}`), result => !result.value.operation && result.value.managedProcesses.length === 1);
    const stateDir = serve.stateDir; await serve.close(); resources.splice(resources.indexOf(serve), 1);
    // Simulate a lagging session snapshot: durable control state comes from the registry.
    const metadataFile = path.join(stateDir, 'sessions', id, 'session.json');
    const metadata = JSON.parse(await fs.readFile(metadataFile, 'utf8')); metadata.managedProcesses = [];
    await fs.writeFile(metadataFile, JSON.stringify(metadata));
    const restarted = await startServe({ workspace, file: 'harness.dml', stateDir, port: 0, model: 'test', provider: 'openai', backend: { complete: async () => ({ text: '' }) } }); resources.push(restarted);
    const response = await fetch(restarted.url + '/api/sessions', { headers: { authorization: `Bearer ${restarted.token}` } });
    const list = await response.json() as any;
    expect(list.sessions.find((session: any) => session.id === id)).toMatchObject({ state: 'closed', managedProcesses: [{ state: 'interrupted', desiredState: 'stopped' }] });
    expect(list.sessions.filter((session: any) => session.state === 'ready')).toHaveLength(0); // Restart never adds a blank Agent.
    expect(await fs.readFile(path.join(stateDir, 'events.jsonl'), 'utf8')).toContain('saved');
    await fs.symlink('..', path.join(workspace, 'state-link'));
    await expect(startServe({ workspace, file: 'harness.dml', stateDir: 'state-link/state', port: 0, model: 'test', provider: 'openai', backend: { complete: async () => ({ text: '' }) } })).rejects.toThrow('symlinks');
    await expect(startServe({ workspace, file: '../outside.dml', stateDir: '.pi/deepclause/serve-other', port: 0, model: 'test', provider: 'openai', backend: { complete: async () => ({ text: '' }) } })).rejects.toThrow();
  }, 60000);
});
