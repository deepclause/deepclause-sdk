import type { AgentVM } from 'deepclause-agentvm';
import { createServer } from 'node:net';
import { resolveShellTimeoutMs } from './shell-limits.js';

let AgentVMClass: (new (options?: { network?: boolean; mounts?: Record<string, string> }) => AgentVM) | null = null;

export interface ShellExecResult {
  success: boolean;
  stdout: string;
  stderr: string;
  exitCode: number;
  summary: string;
  pid?: number;
  backend: 'host' | 'sandbox';
  backendLabel?: string;
  /** Wall-clock duration of the command, in milliseconds. */
  timeMs: number;
}

export interface ShellExecOptions {
  /** Wall-clock timeout in ms; overrides `DC_HOST_SHELL_TIMEOUT_MS`. 0 disables. */
  timeoutMs?: number;
}

export interface ShellExecStartEvent {
  command: string;
  pid?: number;
  backend: 'host' | 'sandbox';
  backendLabel?: string;
}

export interface ShellExecChunkEvent {
  command: string;
  chunk: string;
  pid?: number;
  backend: 'host' | 'sandbox';
  backendLabel?: string;
}

export interface ShellExecExitEvent {
  command: string;
  pid?: number;
  backend: 'host' | 'sandbox';
  backendLabel?: string;
  success: boolean;
  exitCode: number;
  summary: string;
}

export interface ShellExecObserver {
  onStart?: (event: ShellExecStartEvent) => void;
  onStdout?: (event: ShellExecChunkEvent) => void;
  onStderr?: (event: ShellExecChunkEvent) => void;
  onExit?: (event: ShellExecExitEvent) => void;
}

export class AgentVMManager {
  private vm: AgentVM | null = null;
  private queue: Promise<void> = Promise.resolve();
  private stopping: Promise<void> = Promise.resolve();
  private generation = new AbortController();
  readonly kind = 'sandbox' as const;
  private forwards = new Map<number, number>();
  private forwarding = new Map<number, Promise<number>>();

  constructor(
    private readonly workspacePath: string,
    private readonly network: boolean,
    private readonly defaultTimeoutMs?: number,
    private readonly onReset?: () => void,
  ) {}

  /** Trusted host only: fixed guest address, ephemeral loopback TCP listeners. */
  forwardPort(guestPort: number, signal?: AbortSignal): Promise<number> {
    const existing = this.forwarding.get(guestPort); if (existing) return existing;
    const job = this.openForward(guestPort, signal); this.forwarding.set(guestPort, job);
    const clear = () => { if (this.forwarding.get(guestPort) === job) this.forwarding.delete(guestPort); };
    void job.then(clear, clear); return job;
  }
  private async openForward(guestPort: number, signal?: AbortSignal): Promise<number> {
    if (!this.network) throw new Error('VM networking is disabled; use --allow-network');
    if (!Number.isSafeInteger(guestPort) || guestPort < 1024 || guestPort > 65535) throw new Error('Invalid guest app port');
    await this.exec(':', signal, undefined, { timeoutMs: 30000 });
    const vm = this.vm!;
    const old = this.forwards.get(guestPort); if (old) return old;
    for (let attempt = 0; attempt < 5; attempt++) {
      const reservation = createServer();
      const hostPort = await new Promise<number>((resolve, reject) => {
        reservation.once('error', reject);
        reservation.listen(0, '127.0.0.1', () => {
          const address = reservation.address();
          if (!address || typeof address === 'string') { reservation.close(); reject(new Error('No loopback address')); return; }
          reservation.close(error => error ? reject(error) : resolve(address.port));
        });
      });
      if (this.vm !== vm || signal?.aborted) throw new Error('VM reset or cancelled while opening app port');
      try {
        await vm.addPortForward({ hostPort, guestPort, bind: '127.0.0.1' });
        if (this.vm !== vm || signal?.aborted) { vm.removePortForward(hostPort); throw new Error('VM reset or cancelled while opening app port'); }
        this.forwards.set(guestPort, hostPort); return hostPort;
      } catch (error) { if ((error as NodeJS.ErrnoException).code !== 'EADDRINUSE' || attempt === 4) throw error; }
    }
    throw new Error('Unable to allocate an app port');
  }
  removePortForward(guestPort: number): void {
    const hostPort = this.forwards.get(guestPort);
    if (hostPort) { this.vm?.removePortForward(hostPort); this.forwards.delete(guestPort); }
  }

  async exec(
    command: string,
    signal?: AbortSignal,
    observer?: ShellExecObserver,
    options?: ShellExecOptions,
  ): Promise<ShellExecResult> {
    if (signal?.aborted) {
      throw abortError(signal.reason);
    }

    // AgentVM has one command channel. Serialize callers (including processes)
    // and let a queued caller cancel without terminating another caller's command.
    const generation = this.generation.signal;
    const effectiveSignal = signal ? AbortSignal.any([signal, generation]) : generation;
    const job = this.queue.then(() => this.execExclusive(command, effectiveSignal, generation, observer, options));
    this.queue = job.then(() => undefined, () => undefined);
    if (!signal) return job;
    return new Promise((resolve, reject) => {
      const abort = () => reject(abortError(signal.reason));
      signal.addEventListener('abort', abort, { once: true });
      job.then(resolve, reject).finally(() => signal.removeEventListener('abort', abort));
      if (signal.aborted) abort();
    });
  }

  private async execExclusive(
    command: string,
    signal: AbortSignal,
    generation: AbortSignal,
    observer?: ShellExecObserver,
    options?: ShellExecOptions,
  ): Promise<ShellExecResult> {
    if (signal.aborted) throw abortError(signal.reason);
    const startedAt = Date.now();
    const timeoutMs = resolveShellTimeoutMs(options?.timeoutMs ?? this.defaultTimeoutMs);

    let timedOut = false;
    const result = await new Promise<Awaited<ReturnType<AgentVM['exec']>>>((resolve, reject) => {
      let settled = false;
      let timer: ReturnType<typeof setTimeout> | null = null;
      const cleanup = () => {
        signal.removeEventListener('abort', onAbort);
        if (timer) {
          clearTimeout(timer);
          timer = null;
        }
      };
      const finishResolve = (value: Awaited<ReturnType<AgentVM['exec']>>) => {
        if (settled) return;
        settled = true;
        cleanup();
        resolve(value);
      };
      const finishReject = (error: unknown) => {
        if (settled) return;
        settled = true;
        cleanup();
        reject(error);
      };
      const onAbort = () => {
        finishReject(abortError(signal.reason));
        if (!generation.aborted) void this.dispose().catch(() => {});
      };

      signal.addEventListener('abort', onAbort, { once: true });
      if (timeoutMs > 0) {
        timer = setTimeout(() => {
          if (settled || signal.aborted) return;
          timedOut = true;
          finishResolve({
            stdout: '',
            stderr: `Command timed out after ${timeoutMs}ms`,
            exitCode: 124,
          } as unknown as Awaited<ReturnType<AgentVM['exec']>>);
          void this.dispose().catch(() => {});
        }, timeoutMs);
        timer.unref?.();
      }
      void this.getVM(signal)
        .then(vm => {
          if (signal.aborted) throw abortError(signal.reason);
          observer?.onStart?.({ command, backend: this.kind, backendLabel: 'sandbox[agentvm]' });
          return vm.exec(command);
        })
        .then((value) => {
          if (signal.aborted) {
            finishReject(abortError(signal.reason));
            return;
          }
          finishResolve(value);
        })
        .catch((error) => {
          if (signal.aborted) {
            finishReject(abortError(signal.reason));
            return;
          }
          finishReject(error);
          if (!generation.aborted) void this.dispose().catch(() => {});
        });
    });

    const stdout = result.stdout ?? '';
    const stderr = result.stderr ?? '';
    const exitCode = timedOut ? 124 : (result.exitCode ?? 0);
    const execResult: ShellExecResult = {
      success: exitCode === 0,
      stdout,
      stderr,
      exitCode,
      backend: this.kind,
      backendLabel: 'sandbox[agentvm]',
      summary: timedOut
        ? `Command timed out after ${timeoutMs}ms`
        : exitCode === 0
          ? 'Command completed successfully'
          : (stderr || `Command failed with exit code ${exitCode}`),
      timeMs: Date.now() - startedAt,
    };

    if (stdout) {
      observer?.onStdout?.({ command, chunk: stdout, backend: this.kind, backendLabel: execResult.backendLabel });
    }
    if (stderr) {
      observer?.onStderr?.({ command, chunk: stderr, backend: this.kind, backendLabel: execResult.backendLabel });
    }
    observer?.onExit?.({
      command,
      backend: this.kind,
      backendLabel: execResult.backendLabel,
      success: execResult.success,
      exitCode,
      summary: execResult.summary,
    });

    return execResult;
  }

  async dispose(): Promise<void> {
    const vm = this.vm;
    this.vm = null;
    this.forwards.clear(); this.forwarding.clear();
    this.onReset?.();
    const previous = this.generation;
    this.generation = new AbortController();
    previous.abort(new Error('Sandbox was reset or disposed; pending commands were cancelled'));
    if (vm) this.stopping = this.stopping.catch(() => {}).then(() => vm.stop());
    await this.stopping;
  }

  private async getVM(signal: AbortSignal): Promise<AgentVM> {
    await this.stopping;
    if (signal.aborted) throw abortError(signal.reason);
    if (!AgentVMClass) {
      const mod = await import('deepclause-agentvm');
      AgentVMClass = mod.AgentVM;
    }
    if (signal.aborted) throw abortError(signal.reason);
    if (!this.vm) {
      const vm = new AgentVMClass!({
        network: this.network,
        mounts: { '/workspace': this.workspacePath },
      });
      this.vm = vm;
      await vm.start();
      if (signal.aborted) throw abortError(signal.reason);
      // AgentVM uses an interactive ash console. Clear both prompts before any
      // caller command: quoted multiline argv otherwise emits PS2 ("> ") into
      // stdout, corrupting JSON even when the program exits successfully. Do not
      // strip prompt-looking output after execution; it may be genuine data.
      await vm.exec("export PS1='' PS2=''; cd /workspace");
    }
    if (signal.aborted) throw abortError(signal.reason);
    return this.vm;
  }
}

function abortError(reason: unknown): Error {
  return reason instanceof Error
    ? reason
    : Object.assign(new Error('This operation was aborted'), { name: 'AbortError' });
}