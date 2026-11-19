import { describe, expect, it } from 'vitest';
import { LocalProcessHost } from '../src/repl/processes.js';
import { executeWorkEntry } from '../src/work/index.js';

describe('serve runtime seams', () => {
  it('awaits durable process registration before executing, and refuses execution on registration failure', async () => {
    let release!: () => void;
    const gate = new Promise<void>(resolve => { release = resolve; });
    let executions = 0;
    const host = new LocalProcessHost({ sessionId: 'test', beforeRun: async launch => {
      expect(launch.goal).toBe('work'); expect(launch.options.snapshot?.version).toBe('pinned'); await gate;
    }, resolveSnapshot: () => ({ text: 'work.', version: 'pinned' }), resolveBody: () => async () => { executions++; } });
    const pid = host.spawn('work'); await new Promise(resolve => setTimeout(resolve, 10)); expect(executions).toBe(0);
    release(); await new Promise(resolve => setTimeout(resolve, 10)); expect(executions).toBe(1); expect(host.info(pid)?.state).toBe('done');
    const broken = new LocalProcessHost({ sessionId: 'broken', beforeRun: async () => { throw new Error('disk full'); }, resolveBody: () => async () => { executions++; } });
    const failed = broken.spawn('work'); await new Promise(resolve => setTimeout(resolve, 10));
    expect(executions).toBe(1); expect(broken.info(failed)?.state).toBe('crashed');
  });
  it('does not execute a process stopped while registration is pending', async () => {
    let release!: () => void; let executed = false;
    const gate = new Promise<void>(resolve => { release = resolve; });
    const host = new LocalProcessHost({ sessionId: 'test', beforeRun: () => gate, resolveBody: () => async () => { executed = true; } });
    const pid = host.spawn('work'); host.stop(pid); release();
    await new Promise(resolve => setTimeout(resolve, 10)); expect(executed).toBe(false);
  });
  it('applies host Work-input validation after typed decoding and before side effects', async () => {
    let executed = false;
    const result = await executeWorkEntry({ name: 'File', goal: 'file', inputs: [{ name: 'Path', type: 'file' }], outputs: [] }, { Path: 'link.txt' }, async () => { executed = true; return { output: '', solutions: [[]], bindings: [], elapsedMs: 0 }; }, undefined, async values => {
      expect(values.Path).toBe('link.txt'); throw new Error('symlink escapes workspace');
    });
    expect(result).toMatchObject({ ok: false, status: 'failed' }); expect(executed).toBe(false);
  });
});
