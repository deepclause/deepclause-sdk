import type { AgentVM } from 'deepclause-agentvm';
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

  constructor(
    private readonly workspacePath: string,
    private readonly network: boolean,
    private readonly defaultTimeoutMs?: number,
  ) {}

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
      await vm.exec('cd /workspace');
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