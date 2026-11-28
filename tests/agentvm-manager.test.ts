import { afterEach, describe, expect, it, vi } from 'vitest';
import { AgentVMManager } from '../src/system/runtime/agentvm-manager.js';

const fake = vi.hoisted(() => ({
  instances: [] as Array<{ commands: string[]; stopped: boolean; gate?: Promise<void>; options: unknown; forwards: Array<{hostPort:number;guestPort:number;bind:string}>; removed: number[] }>,
  nextStart: undefined as Promise<void> | undefined,
  failStart: false,
}));
vi.mock('deepclause-agentvm', () => ({ AgentVM: class {
  commands: string[] = []; stopped = false; busy = false; gate?: Promise<void>;
  startGate = fake.nextStart;
  forwards: Array<{hostPort:number;guestPort:number;bind:string}> = []; removed: number[] = [];
  async addPortForward(config: {hostPort:number;guestPort:number;bind:string}) { this.forwards.push(config); }
  removePortForward(port: number) { this.removed.push(port); return true; }
  constructor(readonly options: unknown) { fake.instances.push(this); }
  async start() { if (fake.failStart) { fake.failStart = false; throw new Error('VM startup failed'); } await this.startGate; }
  async exec(command: string) {
    if (this.busy) throw new Error('VM is busy');
    this.busy = true; this.commands.push(command);
    try { if (command === 'blocked') await this.gate; return { stdout: command === "export PS1='' PS2=''; cd /workspace" ? '' : command, stderr: '', exitCode: 0 }; }
    finally { this.busy = false; }
  }
  async stop() { this.stopped = true; }
} }));
const managers: AgentVMManager[] = [];
const create = (network = false) => { const manager = new AgentVMManager('/test-workspace', network, 1000); managers.push(manager); return manager; };
const deferred = () => { let resolve!: () => void; const promise = new Promise<void>(done => { resolve = done; }); return { promise, resolve }; };
async function until(predicate: () => boolean) { for (let n = 0; n < 200; n++) { if (predicate()) return; await new Promise(resolve => setTimeout(resolve, 5)); } throw new Error('Timed out'); }
afterEach(async () => { for (const manager of managers.splice(0)) await manager.dispose(); fake.instances.splice(0); fake.nextStart = undefined; fake.failStart = false; });

describe('AgentVM command ownership', () => {
  it('refuses forwarding without network permission before starting a VM', async () => {
    await expect(create().forwardPort(3000)).rejects.toThrow('networking is disabled');
    expect(fake.instances).toHaveLength(0);
  });
  it('coalesces guest-only loopback forwards and removes only owned mappings', async () => {
    const manager = create(true);
    for (const port of [0, 22, 65536, 3000.5]) await expect(manager.forwardPort(port)).rejects.toThrow('Invalid guest');
    const [a,b] = await Promise.all([manager.forwardPort(3000),manager.forwardPort(3000)]);
    expect(a).toBe(b); expect(a).toBeGreaterThan(0);
    expect(fake.instances[0].forwards).toEqual([{hostPort:a,guestPort:3000,bind:'127.0.0.1'}]);
    manager.removePortForward(9999); expect(fake.instances[0].removed).toEqual([]);
    manager.removePortForward(3000); expect(fake.instances[0].removed).toEqual([a]);
  });
  it('serializes concurrent callers, including startup, with one workspace-mounted non-network VM', async () => {
    const manager = create(); const boot = deferred(); fake.nextStart = boot.promise;
    const first = manager.exec('first'); const second = manager.exec('second');
    await until(() => fake.instances.length === 1); boot.resolve();
    expect((await Promise.all([first, second])).map(result => result.stdout)).toEqual(['first', 'second']);
    expect(fake.instances).toHaveLength(1);
    expect(fake.instances[0].commands).toEqual(["export PS1='' PS2=''; cd /workspace", 'first', 'second']);
    expect(fake.instances[0].options).toEqual({ network: false, mounts: { '/workspace': '/test-workspace' } });
  });

  it('cancels a queued command without stopping the active caller', async () => {
    const manager = create(); await manager.exec('warm');
    const active = deferred(); fake.instances[0].gate = active.promise;
    const first = manager.exec('blocked'); await until(() => fake.instances[0].commands.includes('blocked'));
    const controller = new AbortController(); const second = manager.exec('must-not-run', controller.signal);
    const cancelled = expect(second).rejects.toThrow('queued cancellation');
    controller.abort(new Error('queued cancellation')); await cancelled;
    expect(fake.instances[0].stopped).toBe(false);
    active.resolve(); await first;
    expect((await manager.exec('third')).stdout).toBe('third');
    expect(fake.instances[0].commands).not.toContain('must-not-run');
  });

  it('cancels VM startup promptly and never executes a command after late startup completion', async () => {
    const manager = create(); const boot = deferred(); fake.nextStart = boot.promise;
    const controller = new AbortController(); const run = manager.exec('must-not-run', controller.signal);
    const cancelled = expect(run).rejects.toThrow('cancel startup');
    await until(() => fake.instances.length === 1);
    controller.abort(new Error('cancel startup')); await cancelled; await manager.dispose();
    expect(fake.instances[0].stopped).toBe(true);
    boot.resolve(); fake.nextStart = undefined;
    expect((await manager.exec('fresh')).stdout).toBe('fresh');
    expect(fake.instances[0].commands).toEqual([]);
    expect(fake.instances).toHaveLength(2);
  });

  it('returns timeout status, resets the VM, and does not replay queued work', async () => {
    const manager = create(); await manager.exec('warm');
    const active = deferred(); fake.instances[0].gate = active.promise;
    const first = manager.exec('blocked', undefined, undefined, { timeoutMs: 15 });
    const queued = manager.exec('must-not-replay'); const cancelled = expect(queued).rejects.toThrow(/reset|cancel/i);
    expect(await first).toMatchObject({ success: false, exitCode: 124, backend: 'sandbox' }); await cancelled;
    expect(fake.instances[0].stopped).toBe(true);
    expect((await manager.exec('fresh')).stdout).toBe('fresh');
    expect(fake.instances[0].commands).not.toContain('must-not-replay'); active.resolve();
  });

  it('bounds startup itself by the command timeout and prevents late execution', async () => {
    const manager = create(); const boot = deferred(); fake.nextStart = boot.promise;
    const run = manager.exec('must-not-run', undefined, undefined, { timeoutMs: 15 });
    await until(() => fake.instances.length === 1);
    expect(await run).toMatchObject({ success: false, exitCode: 124 });
    expect(fake.instances[0].stopped).toBe(true);
    boot.resolve(); fake.nextStart = undefined;
    expect((await manager.exec('fresh')).stdout).toBe('fresh');
    expect(fake.instances[0].commands).toEqual([]);
  });

  it('recovers with a fresh VM after startup failure, without falling back to the host', async () => {
    const manager = create(); fake.failStart = true;
    await expect(manager.exec('first')).rejects.toThrow('VM startup failed');
    expect((await manager.exec('second')).stdout).toBe('second');
    expect(fake.instances).toHaveLength(2); expect(fake.instances[0].stopped).toBe(true);
    expect(fake.instances[1].commands).toEqual(["export PS1='' PS2=''; cd /workspace", 'second']);
  });
});
