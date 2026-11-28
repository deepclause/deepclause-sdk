import { afterEach, describe, expect, it, vi } from 'vitest';
import { mkdtemp, readFile, readdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { spawn, spawnSync, type ChildProcessWithoutNullStreams } from 'node:child_process';
import { stripVTControlCharacters } from 'node:util';
import { CliAgentInbox } from '../src/cli/agent-inbox.js';
import { createReplRuntime, dispatchReplInput } from '../src/cli/repl.js';
import type { DMLEvent } from '../src/types.js';

vi.mock('../src/cli/config.js', async importOriginal => {
  const original = await importOriginal<typeof import('../src/cli/config.js')>();
  return { ...original, loadReplConfig: async () => {
    const config = original.getDefaultConfig();
    config.providers = { openai: { apiKey: 'test-only-not-used' } };
    config.repl.history = { ...config.repl.history, dir: '.pi/deepclause/repl' };
    return config;
  } };
});
const directories: string[] = [];
const children: ChildProcessWithoutNullStreams[] = [];
afterEach(async () => {
  for (const child of children.splice(0)) {
    if (child.exitCode === null) {
      // Only test-owned process groups; never touch user REPL processes.
      try { process.kill(-child.pid!, 'SIGKILL'); } catch { child.kill('SIGKILL'); }
      await new Promise<void>(resolve => child.once('close', () => resolve()));
    }
  }
  for (const dir of directories.splice(0)) await rm(dir, { recursive: true, force: true });
});
async function workspace() { const dir = await mkdtemp(path.join(tmpdir(), 'dc-cli-inbox-')); directories.push(dir); return dir; }
const tick = () => new Promise(resolve => setTimeout(resolve, 20));
async function until(test: () => boolean, details: () => string = () => '', timeout = 30000) {
  const started = Date.now();
  while (!test()) { if (Date.now() - started > timeout) throw new Error(`Timed out\n${details().slice(-14000)}`); await tick(); }
}
async function host(mode: 'stream' | 'plain' | 'tui', hookless = false) {
  const dir = await workspace();
  const args = ['--import', 'tsx', path.resolve('tests/fixtures/cli-inbox-host.ts'), dir, mode, hookless ? 'hookless' : 'hooks'];
  const quote = (value: string) => `'${value.replace(/'/g, `'\\''`)}'`;
  const child = mode === 'stream'
    ? spawn(process.execPath, args, { detached: true, stdio: 'pipe' })
    : spawn('script', ['-qefc', `stty cols 110 rows 34; exec ${[process.execPath, ...args].map(quote).join(' ')}`, '/dev/null'], {
      detached: true, stdio: 'pipe', env: { ...process.env, TERM: 'xterm-256color' },
    });
  children.push(child);
  let output = '';
  child.stdout.on('data', data => { output += data; });
  child.stderr.on('data', data => { output += data; });
  const text = () => stripVTControlCharacters(output);
  const wait = (value: string) => until(() => text().includes(value), text);
  const send = (value: string) => child.stdin.write(value);
  await wait(mode === 'tui' ? 'WORK' : 'fixture ready');
  return { dir, child, text, wait, send, enter: mode === 'stream' ? '\n' : '\r' };
}

describe('CLI inbox ownership', () => {
  it('wires runtime creation to host scheduling and the current renderer, not a detached silent pump', async () => {
    const runtime = await createReplRuntime({ workspace: await workspace(), mode: 'work', backend: 'env', model: 'openai/gpt-4o', noTools: true });
    const events: DMLEvent[] = [];
    try {
      const load = await runtime.repl.session.loadCode(`
message(C,S,S,reply(T)) :- get_dict(message,C,T).
shell(_{kind:agent,system:"Test",host_tools:[],tools:[],workflows:[],inbox:_{sources:[process]},hooks:_{on_message:"message"}}).`);
      expect(load.error).toBeUndefined();
      const ref = (await runtime.repl.session.handleAgentInboxRequest({ op: 'agent_self' })).term.slice(3, -1);
      const waiting = runtime.agentInbox!.waitForInput(new Promise<string>(() => {}));
      await runtime.repl.session.handleAgentInboxRequest({ op: 'agent_post', to: ref, message: JSON.stringify({ text: 'visible background' }) },
        { pid: { node: 'local', session: 'fixture', id: 'child' }, name: 'child' });
      expect(await waiting).toEqual({ kind: 'inbox' });
      expect(runtime.repl.session.agentInboxStatus().pending).toBe(1);
      runtime.renderer.render = event => events.push(event);
      await runtime.agentInbox!.drain(runtime.repl, event => runtime.renderer.render(event));
      expect(events.filter(e => e.type === 'answer').map(e => e.content)).toEqual(['visible background']);
      expect(events.filter(e => e.type === 'agent_message')).toHaveLength(1);
      await dispatchReplInput(runtime, { kind: 'prompt', prompt: 'next human' });
      expect(events.filter(e => e.type === 'answer').map(e => e.content)).toEqual(['visible background', 'next human']);
    } finally { await runtime.repl.dispose(); runtime.renderer.dispose(); await runtime.toolset.dispose(); }
  });

  it('prioritizes an already submitted human line, retains pending reads and does not wake restored/paused input', async () => {
    const inbox = new CliAgentInbox();
    inbox.notify({ pending: 1, autoTurns: 0 });
    expect(await inbox.waitForInput(Promise.resolve('human first'))).toEqual({ kind: 'input', value: 'human first' });
    let submit!: (value: string) => void;
    const line = new Promise<string>(resolve => { submit = resolve; });
    expect(await inbox.waitForInput(line)).toEqual({ kind: 'inbox' });
    inbox.status({ pending: 1, paused: 'Restored', autoTurns: 0 });
    const next = inbox.waitForInput(line);
    expect(await Promise.race([next, tick().then(() => 'held')])).toBe('held');
    submit('not lost');
    expect(await next).toEqual({ kind: 'input', value: 'not lost' });
    expect(inbox.hasReady).toBe(false);
    inbox.notify({ pending: 1, autoTurns: 0 }); inbox.reset();
    expect(inbox.hasReady).toBe(false);
  });

  it('delivers direct, consume and continue outcomes while piped stdin stays idle, with truthful nonduplicate history', async () => {
    const cli = await host('stream');
    cli.send('start\n');
    await cli.wait('continued background answer');
    const parsed = cli.text().split(/\r?\n/).filter(line => line.startsWith('{')).map(line => JSON.parse(line));
    expect(parsed.filter(e => e.type === 'answer').map(e => e.content)).toEqual(['launch acknowledged', 'background result']);
    expect(parsed.filter(e => e.type === 'stream').map(e => e.content)).toEqual(['continued background answer']);
    expect(parsed.filter(e => e.type === 'agent_message')).toHaveLength(3);
    cli.send('/halt\n');
    await until(() => cli.child.exitCode !== null, cli.text);
    expect(cli.child.exitCode).toBe(0);
    const sessions = path.join(cli.dir, '.pi/deepclause/repl/sessions');
    const [id] = (await readdir(sessions)).filter(id => !id.includes('__w_'));
    const recorded = await readFile(path.join(sessions, id, 'turns.jsonl'), 'utf8');
    expect(recorded, `session ${id}; entries ${(await readdir(sessions)).join(', ')}; output ${cli.text()}`).not.toBe('');
    const turns = recorded.trim().split('\n').filter(Boolean).map(line => JSON.parse(line)).filter(turn => turn.outcome !== 'running');
    expect(turns.filter(t => t.source === 'process')).toHaveLength(3);
    expect(new Set(turns.filter(t => t.source === 'process').map(t => t.messageId)).size).toBe(3);
    expect(turns.filter(t => t.source !== 'process').map(t => t.request)).toEqual(['start']);
    expect(await readdir(cli.dir)).toEqual(['.pi']);
  }, 60000);
});

const hasPty = process.platform === 'linux' && spawnSync('script', ['--version']).status === 0;
describe.skipIf(!hasPty)('real PTY Work background delivery', () => {
  it.each(['plain', 'tui'] as const)('%s renders while idle, serializes a foreground turn and preserves the draft', async mode => {
    const cli = await host(mode);
    cli.send(`start serial${cli.enter}`);
    await cli.wait('launch acknowledged');
    cli.send(`foreground${cli.enter}`);
    await cli.wait('foreground finished');
    await cli.wait('background result');
    expect(cli.text().indexOf('foreground finished')).toBeLessThan(cli.text().indexOf('background result'));
    cli.send('typed draft');
    await cli.wait('continued background answer');
    await cli.wait('Background ·');
    cli.send(cli.enter);
    await cli.wait('echo: typed draft');
    cli.send(`/halt${cli.enter}`);
    await until(() => cli.child.exitCode !== null, cli.text);
    expect(cli.child.exitCode).toBe(0);
  }, 60000);

  it.each(['plain', 'tui'] as const)('%s background input borrows and restores the unsent draft', async mode => {
    const cli = await host(mode);
    cli.send(`ask${cli.enter}`);
    await cli.wait('question scheduled');
    cli.send('unsent draft');
    await cli.wait('Background confirmation');
    cli.send(`yes${cli.enter}`);
    await cli.wait('confirmed: yes');
    cli.send(cli.enter);
    await cli.wait('echo: unsent draft');
    cli.send(`/halt${cli.enter}`);
    await until(() => cli.child.exitCode !== null, cli.text);
    expect(cli.child.exitCode).toBe(0);
  }, 60000);

  it.each([false, true])('TUI queues foreground input instead of crashing on steering (hookless inbox=%s)', async hookless => {
    const cli = await host('tui', hookless);
    cli.send(`slow${cli.enter}`);
    await cli.wait('running');
    cli.send(`queued human${cli.enter}`);
    await cli.wait('slow completed');
    await cli.wait('echo: queued human');
    expect(cli.text()).not.toContain('Steering is not supported');
    cli.send(`/halt${cli.enter}`);
    await until(() => cli.child.exitCode !== null, cli.text);
    expect(cli.child.exitCode).toBe(0);
  }, 60000);

  it('TUI Escape cancels a background input without stealing the next prompt or replaying delivery', async () => {
    const cli = await host('tui');
    cli.send(`ask${cli.enter}`);
    await cli.wait('Background confirmation');
    cli.send('\x1b');
    await cli.wait('interrupted');
    await new Promise(resolve => setTimeout(resolve, 100));
    cli.send(`after cancel${cli.enter}`);
    await cli.wait('echo: after cancel');
    expect(cli.text()).not.toContain('confirmed:');
    cli.send(`/halt${cli.enter}`);
    await until(() => cli.child.exitCode !== null, cli.text);
    const sessions = path.join(cli.dir, '.pi/deepclause/repl/sessions');
    const [id] = (await readdir(sessions)).filter(id => !id.includes('__w_'));
    const snapshot = JSON.parse(await readFile(path.join(sessions, id, 'agent-inbox.json'), 'utf8'));
    expect(snapshot.messages).toHaveLength(1);
    expect(snapshot.messages[0].status).toBe('interrupted');
  }, 60000);
});
