import { afterEach, describe, expect, it } from 'vitest';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';
import { startServe, type ServeOptions } from '../src/serve/server.js';
import { readNamedHarness } from '../src/serve/harness.js';
import type { LLMBackend, LLMBackendRequest } from '../src/types.js';

const source = `
uppercase(Text, Upper) :- string_upper(Text, Upper).
launch(Result) :- spawn(background, P), term_string(P, Result).
background :- output("background-start"), receive(_).
shell(_{kind:agent,system:"Concise helper",host_tools:[],tools:[],workflows:[
 _{name:"Uppercase",goal:"uppercase",inputs:[_{name:"Text",type:string}],outputs:[_{name:"Upper",type:string}]},
 _{name:"Launch",goal:"launch",inputs:[],outputs:[_{name:"Result",type:string}]}
]}).`;
const directories: string[] = [];
const servers: Awaited<ReturnType<typeof startServe>>[] = [];
afterEach(async () => { for (const server of servers.splice(0)) await server.close(); for (const directory of directories.splice(0)) await fs.rm(directory, { recursive: true, force: true }); });
async function workspace() { const directory = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-serve-sessions-')); directories.push(directory); return directory; }
const naming = (request: LLMBackendRequest) => request.messages[0]?.content.includes('Generate a short session title');
function client(server: Awaited<ReturnType<typeof startServe>>) {
  return async (route: string, body?: unknown, method = body === undefined ? 'GET' : 'POST') => {
    const response = await fetch(`${server.url}/api/${route}`, { method, headers: { Authorization: `Bearer ${server.token}`, ...(body === undefined ? {} : { 'Content-Type': 'application/json' }) }, body: body === undefined ? undefined : JSON.stringify(body) });
    return { status: response.status, value: await response.json() as any };
  };
}
async function start(extra: Partial<ServeOptions> = {}, program = source, directory?: string) {
  const root = directory ?? await workspace(); await fs.writeFile(path.join(root, 'harness.dml'), program);
  const server = await startServe({ workspace: root, file: 'harness.dml', port: 0, model: 'test', provider: 'openai', backend: { complete: async () => ({ text: 'Hello' }) }, ...extra }); servers.push(server);
  const request = client(server); const sessions = (await request('sessions')).value.sessions;
  return { root, server, request, id: sessions.find((session: any) => session.state === 'ready')?.id as string };
}
async function until<T>(read: () => Promise<T>, predicate: (value: T) => boolean, timeout = 20000): Promise<T> {
  const end = Date.now() + timeout;
  while (Date.now() < end) { const value = await read(); if (predicate(value)) return value; await new Promise(resolve => setTimeout(resolve, 50)); }
  throw new Error('Timed out waiting for state');
}
describe('serve conversation and workflow session semantics', () => {
  it('creates named independent workflow runs without changing the selected agent or calling the model', async () => {
    let calls = 0;
    const { request, id } = await start({ backend: { complete: async () => { calls++; return { text: 'unused' }; } } });
    expect((await request(`sessions/${id}`)).value.kind).toBe('agent');
    expect((await request('sessions', { kind: 'workflow' })).status).toBe(400);
    expect((await request('workflows/Uppercase/runs', { inputs: { Text: 3 } })).status).toBe(400);
    expect((await request('sessions')).value.sessions).toHaveLength(1);
    const started = await request('workflows/Uppercase/runs', { inputs: { Text: 'first' } });
    expect(started.status).toBe(202);
    const run = started.value.sessionId;
    expect(run).not.toBe(id); expect(started.value.session).toMatchObject({ kind: 'workflow', title: 'Uppercase', titleSource: 'workflow', workflow: { name: 'Uppercase' } });
    const result = await until(() => request(`sessions/${run}`), response => !response.value.operation);
    expect(result.value.workflow).toMatchObject({ status: 'succeeded', inputs: { Text: 'first' }, result: { ok: true, outputs: { Upper: 'FIRST' } } });
    expect((await request(`sessions/${run}/operations`, { kind: 'chat', text: 'hello' })).status).toBe(409);
    expect((await request(`sessions/${run}/operations`, { kind: 'workflow', name: 'Uppercase', inputs: { Text: 'repeat' } })).status).toBe(409);
    expect((await request(`sessions/${run}/continue`, {})).status).toBe(409);
    expect((await request(`sessions/${run}`, { title: 'wrong name' }, 'PATCH')).status).toBe(409);
    const second = (await request('workflows/Uppercase/runs', { inputs: { Text: 'second' } })).value.sessionId;
    expect(second).not.toBe(run);
    await until(() => request(`sessions/${second}`), response => !response.value.operation);
    expect((await request(`sessions/${id}`)).value).toMatchObject({ kind: 'agent', titleSource: 'default', state: 'ready' });
    expect((await request(`events/history?sessionId=${id}`)).value.events.some((event: any) => event.kind === 'operation_started')).toBe(false);
    expect(calls).toBe(0);
  }, 60000);

  it('continues archived agent memory across server restart, reports stopped processes and accounts automatic titles', async () => {
    const chats: LLMBackendRequest[] = [];
    const backend: LLMBackend = { complete: async request => {
      if (naming(request)) { expect(request.tools).toEqual([]); expect(request.maxTokens).toBe(64); return { text: 'Favorite color discussion', usage: { inputTokens: 1, outputTokens: 1, totalTokens: 2 } }; }
      chats.push(request); return { text: 'Your color is cerulean.', usage: { inputTokens: 2, outputTokens: 3, totalTokens: 5 } };
    } };
    const first = await start({ backend }); const id = first.id;
    expect((await first.request(`sessions/${id}/operations`, { kind: 'chat', text: 'My favorite color is cerulean.' })).status).toBe(202);
    const titled = await until(() => first.request(`sessions/${id}`), response => response.value.titleSource === 'auto' && !response.value.operation);
    expect(titled.value.title).toBe('Favorite color discussion');
    expect(titled.value.usage).toMatchObject({ inputTokens: 3, outputTokens: 4 });
    await first.request(`sessions/${id}/operations`, { kind: 'workflow', name: 'Launch', inputs: {} });
    const before = await until(() => first.request(`sessions/${id}`), response => !response.value.operation && response.value.managedProcesses.length > 0 && response.value.processes.length > 0);
    const process = before.value.managedProcesses[0];
    const savedTrace = (await first.request(`sessions/${id}/processes/${process.id}/trace`)).value;
    expect(savedTrace.entries.length).toBeGreaterThan(0);
    await first.server.close();
    const second = await start({ backend, model: 'new-selected-model' }, source, first.root);
    expect((await second.request(`sessions/${id}`)).value.state).toBe('closed');
    const resumed = await Promise.all([second.request(`sessions/${id}/continue`, {}), second.request(`sessions/${id}/continue`, {})]);
    for (const response of resumed) {
      expect(response.status).toBe(200); expect(response.value).toMatchObject({ id, kind: 'agent', state: 'ready', title: 'Favorite color discussion', model: 'new-selected-model', suspended: false, inputs: [], forms: [] });
      expect(response.value.continuation.lostProcesses).toEqual([expect.objectContaining({ id: process.id })]); expect(response.value.continuation.notice).toContain('NOT restarted');
    }
    await new Promise(resolve => setTimeout(resolve, 600)); // Process poll must not erase archived rows.
    const processes = (await second.request(`sessions/${id}/processes`)).value;
    expect(processes).toHaveLength(1); expect(processes[0].state).toBe('interrupted');
    const oldTrace = (await second.request(`sessions/${id}/processes/${process.id}/trace`)).value;
    expect(oldTrace.entries).toEqual(savedTrace.entries); // Never query/overwrite it with a new runtime's empty trace.
    expect((await second.request(`sessions/${id}/operations`, { kind: 'chat', text: 'What color did I ask you to remember?' })).status).toBe(202);
    await until(() => second.request(`sessions/${id}`), response => !response.value.operation);
    expect(chats).toHaveLength(2);
    expect(chats[1].messages.some(message => message.role === 'user' && message.content.includes('My favorite color is cerulean.'))).toBe(true);
    expect(JSON.stringify(chats[1].messages)).toContain('This session was reloaded');
    const history = (await second.request(`events/history?sessionId=${id}`)).value.events;
    expect(history.filter((event: any) => event.kind === 'session_continued')).toHaveLength(1);
    expect(history.some((event: any) => event.kind === 'usage' && event.payload.source === 'session_title')).toBe(true);
    expect((await second.request(`sessions/${id}/continue`, {})).value.state).toBe('ready');
    await second.request(`sessions/${id}/operations`, { kind: 'workflow', name: 'Launch', inputs: {} });
    const launched = await until(() => second.request(`sessions/${id}`), response => !response.value.operation && response.value.managedProcesses.length === 2 && response.value.processes.length === 2);
    expect(launched.value.managedProcesses[1].attempt.pid).not.toEqual(process.attempt.pid);
    expect(launched.value.managedProcesses[0]).toMatchObject({ id: process.id, state: 'interrupted' });
    expect(launched.value.managedProcesses[1].state).not.toBe('interrupted');
  }, 80000);

  it('reopens on send across file/name aliases without losing the original history namespace', async () => {
    const chats: LLMBackendRequest[] = [];
    const backend: LLMBackend = { complete: async request => {
      if (!naming(request)) chats.push(request);
      return { text: naming(request) ? 'Deployment path discussion' : 'I remember your deployment question.' };
    } };
    const first = await start({ backend }); // Explicit harness.dml used the label "harness".
    await first.request(`sessions/${first.id}/operations`, { kind: 'chat', text: 'Remember my question about deployment paths.' });
    await until(() => first.request(`sessions/${first.id}`), response => !response.value.operation);
    const old = (await first.request(`sessions/${first.id}`)).value;
    await first.server.close();
    const second = await start({ backend, harness: 'main' }, source, first.root);
    expect((await second.request('harness')).value.hash).toBe(old.hash);
    expect((await second.request(`sessions/${first.id}`)).value.harness).toBe('harness');
    const sent = await second.request(`sessions/${first.id}/operations`, { kind: 'chat', text: 'Continue discussing those paths.' });
    expect(sent.status).toBe(202);
    const reopened = await until(() => second.request(`sessions/${first.id}`), response => !response.value.operation);
    expect(reopened.value).toMatchObject({ id: first.id, state: 'ready', harness: 'harness', continuation: { lostProcesses: [] } });
    expect(chats).toHaveLength(2);
    expect(chats[1].messages.some(message => message.role === 'user' && message.content.includes('Remember my question about deployment paths.'))).toBe(true);
    const history = (await second.request(`events/history?sessionId=${first.id}`)).value.events;
    expect(history.filter((record: any) => record.kind === 'session_continued')).toHaveLength(1);
    expect(history.filter((record: any) => record.kind === 'operation_started' && record.payload.kind === 'chat')).toHaveLength(2);
  }, 60000);

  it('titles an untitled continued conversation from its restored questions, not just the next message', async () => {
    const first = await start();
    await first.request(`sessions/${first.id}/operations`, { kind: 'chat', text: 'How should I design a durable queue?' });
    await until(() => first.request(`sessions/${first.id}`), response => !response.value.operation && response.value.titleSource === 'auto');
    await first.server.close();
    const file = path.join(first.server.stateDir, 'sessions', first.id, 'session.json');
    const metadata = JSON.parse(await fs.readFile(file, 'utf8')); metadata.title = 'New session'; delete metadata.titleSource; delete metadata.chatTurns;
    await fs.writeFile(file, JSON.stringify(metadata));
    let context = '';
    const second = await start({ backend: { complete: async request => { if (naming(request)) context = request.messages[1].content; return { text: 'Durable queue design' }; } } }, source, first.root);
    expect((await second.request(`sessions/${first.id}/continue`, {})).status).toBe(200);
    await until(() => second.request(`sessions/${first.id}`), response => response.value.title === 'Durable queue design');
    expect(context).toContain('How should I design a durable queue?');
  }, 60000);

  it('lets manual naming win an in-flight automatic title and treats title errors as non-fatal', async () => {
    let titleStarted = false; let aborted = false; let finishTitle!: (value: { text: string }) => void;
    const { request, id } = await start({ backend: { complete: request => {
      if (!naming(request)) return Promise.resolve({ text: 'Chat result' });
      titleStarted = true;
      request.signal?.addEventListener('abort', () => { aborted = true; }, { once: true });
      return new Promise(resolve => { finishTitle = resolve; });
    } } });
    await request(`sessions/${id}/operations`, { kind: 'chat', text: 'Discuss architecture' });
    await until(async () => titleStarted, Boolean);
    expect((await request(`sessions/${id}`, { title: 'My chosen name' }, 'PATCH')).status).toBe(200);
    finishTitle({ text: 'Do not overwrite me' }); await new Promise(resolve => setTimeout(resolve, 150));
    expect(aborted).toBe(true); expect((await request(`sessions/${id}`)).value).toMatchObject({ state: 'ready', title: 'My chosen name', titleSource: 'user' });
    const failed = await start({ backend: { complete: async request => { if (naming(request)) throw new Error('Title unavailable'); return { text: 'Answer succeeds' }; } } });
    await failed.request(`sessions/${failed.id}/operations`, { kind: 'chat', text: 'My important question' });
    const result = await until(() => failed.request(`sessions/${failed.id}`), response => response.value.naming === 'failed');
    expect(result.value).toMatchObject({ state: 'ready', title: 'My important question', titleSource: 'auto' });
  }, 60000);

  it('refuses cross-deployment continuation without discarding saved conversation history', async () => {
    const first = await start(); await first.server.close();
    const second = await start({}, source.replace('Concise helper', 'Different deployed instructions'), first.root);
    expect((await second.request(`sessions/${first.id}/continue`, {})).status).toBe(409);
    expect((await second.request(`sessions/${first.id}/operations`, { kind: 'chat', text: 'Do not replay against different code.' })).status).toBe(409);
    expect((await second.request(`sessions/${first.id}`)).value.state).toBe('closed');
  }, 50000);

  it('has no blank agent in workflow-only deployments and publishes authenticated typed curl/OpenAPI docs', async () => {
    const { request, server } = await start({ backend: { complete: async () => ({ text: '```mermaid\nflowchart TD\n A[Start] --> B[Done]\n```', usage: { inputTokens: 1, outputTokens: 1, totalTokens: 2 } }) } }, source.replace('kind:agent', 'kind:workflow').replace('system:"Concise helper",', ''));
    expect((await request('sessions')).value.sessions).toEqual([]);
    expect((await request('sessions', {})).status).toBe(409);
    const ui = await (await fetch(server.url)).text();
    expect(ui).toContain('id="info"'); expect(ui).not.toContain('Assistant tools'); expect(ui).not.toContain('Host capabilities');
    expect((await fetch(server.url + '/api-docs')).status).toBe(200);
    expect((await fetch(server.url + '/api/docs')).status).toBe(401);
    const docs = (await request('docs')).value;
    expect(docs.deployment).toMatchObject({ shellKind: 'workflow', model: 'test' });
    expect(JSON.stringify(docs)).not.toContain(server.token);
    expect(docs.sections.some((section: any) => section.title === 'New agent conversation')).toBe(false);
    const workflow = docs.sections.find((section: any) => section.path === '/api/workflows/Uppercase/runs');
    expect(workflow.curl).toContain('"inputs":{"Text":"example"}'); expect(workflow.curl).toContain('$DC_SERVE_TOKEN');
    const spec = (await request('openapi.json')).value;
    expect(spec.openapi).toBe('3.1.0'); expect(spec.paths['/api/workflows/Uppercase/runs'].post.requestBody.content['application/json'].schema.properties.inputs.properties.Text).toMatchObject({ type: 'string' });
    expect((await request('diagrams', { entry: 'uppercase' })).status).toBe(202);
    await until(() => request('events/history'), response => response.value.events.some((event: any) => event.kind === 'diagram_finished'), 30000);
    expect((await request('sessions')).value.sessions).toEqual([]); // Diagrams need no blank user session.
    const started = await request('workflows/Uppercase/runs', { inputs: { Text: 'workflow only' } }); expect(started.status).toBe(202);
    await until(() => request(`sessions/${started.value.sessionId}`), response => !response.value.operation);
  }, 50000);

  it('classifies legacy workflow-only history without pretending it is a resumable agent', async () => {
    const program = source.replace('kind:agent', 'kind:workflow').replace('system:"Concise helper",', '');
    const first = await start({}, program);
    const run = (await first.request('workflows/Uppercase/runs', { inputs: { Text: 'legacy' } })).value.sessionId;
    await until(() => first.request(`sessions/${run}`), response => !response.value.operation);
    await first.server.close();
    const file = path.join(first.server.stateDir, 'sessions', run, 'session.json');
    const metadata = JSON.parse(await fs.readFile(file, 'utf8')); delete metadata.kind; delete metadata.workflow; delete metadata.titleSource; metadata.title = 'New session';
    await fs.writeFile(file, JSON.stringify(metadata));
    const second = await start({}, program, first.root);
    expect((await second.request(`sessions/${run}`)).value).toMatchObject({ kind: 'workflow', title: 'Uppercase', workflow: { legacy: true, name: 'Uppercase', status: 'succeeded' } });
    expect((await second.request(`sessions/${run}/continue`, {})).status).toBe(409);
  }, 60000);

  it('loads named harnesses read-only from both stores, including HEAD-only slots and SDK precedence', async () => {
    const root = await workspace(); const slot = path.join(root, '.pi/deepclause/repl/harnesses/saved');
    await fs.mkdir(path.join(slot, 'versions'), { recursive: true });
    await fs.writeFile(path.join(slot, 'HEAD.json'), JSON.stringify({ version: 3 }));
    await fs.writeFile(path.join(slot, 'versions/0003_saved.json'), JSON.stringify({ module: source }));
    expect(await readNamedHarness(root, 'saved')).toBe(source);
    const server = await startServe({ workspace: root, harness: 'saved', port: 0, model: 'test', provider: 'openai', backend: { complete: async () => ({ text: '' }) } }); servers.push(server);
    expect((await client(server)('harness')).value.harness).toBe('saved');
    await expect(fs.stat(path.join(slot, 'harness.dml'))).rejects.toThrow(); // No standalone initialization/migration.
    await expect(readNamedHarness(root, '../outside')).rejects.toThrow();
    await expect(readNamedHarness(root, 'missing')).rejects.toThrow(/No stored harness/);
    await expect(fs.stat(path.join(root, '.deepclause'))).rejects.toThrow(); // Looking up pi slots never initializes the standalone store.
    const standalone = path.join(root, '.deepclause/repl/harnesses/saved'); await fs.mkdir(standalone, { recursive: true });
    const sdkSource = source.replace('Concise helper', 'Standalone SDK helper');
    await fs.writeFile(path.join(standalone, 'harness.dml'), sdkSource);
    expect(await readNamedHarness(root, 'saved')).toBe(sdkSource);
    await fs.mkdir(path.join(standalone, 'versions'));
    await fs.writeFile(path.join(standalone, 'HEAD.json'), JSON.stringify({ version: 2 }));
    await fs.writeFile(path.join(standalone, 'versions/0002_saved.json'), JSON.stringify({ module: sdkSource }));
    await fs.rm(path.join(standalone, 'harness.dml'));
    expect(await readNamedHarness(root, 'saved')).toBe(sdkSource); // SDK HEAD precedes the secondary store too.
    expect(await fs.readdir(standalone)).toEqual(['HEAD.json', 'versions']);
  }, 40000);
});
