import { Worker } from 'node:worker_threads';
import { existsSync } from 'node:fs';
import * as path from 'node:path';
import * as fs from 'node:fs/promises';
import { randomUUID } from 'node:crypto';
import type { LLMBackend, LLMBackendResponse, FormEventPayload } from '../types.js';
import { createReplToolset, type ReplToolset } from '../repl/toolset.js';
import { pidKey, type ProcessEvent, type ProcessLaunch } from '../repl/processes.js';
import { workInvocation, type WorkSpec, type WorkSnapshot } from '../work/index.js';
import { EventJournal, atomicJson } from './storage.js';
import { SERVE_PROTOCOL_VERSION, type FromRuntime, type RuntimeInit, type SessionView, type ManagedProcess, type Operation, type ModelPayload } from './protocol.js';
import type { HostShellConfig } from '../system/runtime/shell-manager.js';

export interface SessionOptions {
  workspace: string;
  /** Short-lived read-only diagram runtime, not a user conversation. */
  transient?: boolean;
  stateDir: string;
  harness: string;
  source?: string;
  snapshot?: WorkSnapshot;
  backend: LLMBackend;
  modelResolver?: import('../repl/model-resolver.js').ModelResolver;
  model: string;
  provider: RuntimeInit['provider'];
  contextWindow?: number;
  compaction?: RuntimeInit['compaction'];
  gasLimit?: number;
  maxModelCalls?: number;
  maxDepth?: number;
  tools?: string[];
  sandbox?: boolean;
  requireSandbox?: boolean;
  shell?: HostShellConfig;
  network?: boolean;
  redactions?: string[];
  operationTimeoutMs?: number;
  startupTimeoutMs?: number;
}
interface Pending { resolve: (value: unknown) => void; reject: (error: Error) => void; timer: ReturnType<typeof setTimeout> }

export class LiveSession {
  readonly id = `s_${randomUUID().replace(/-/g, '')}`;
  spec!: WorkSpec;
  readonly view: SessionView = { id: this.id, title: 'New session', state: 'opening', createdAt: new Date().toISOString(), processes: [], inputs: [], forms: [], suspended: false, usage: { inputTokens: 0, outputTokens: 0 }, managedProcesses: [] };
  private worker?: Worker;
  private toolset?: ReplToolset;
  private pending = new Map<string, Pending>();
  private needs = new Map<string, AbortController>();
  private managed: ManagedProcess[] = [];
  private processWrites: Promise<void> = Promise.resolve();
  private operationTimer?: ReturnType<typeof setTimeout>;
  private cancelTimer?: ReturnType<typeof setTimeout>;
  private processesJson = '';
  private unregisteredEvents = new Map<string, ProcessEvent[]>();
  private closing = false;
  private closePromise?: Promise<void>;
  private ready?: { resolve: () => void; reject: (error: Error) => void };
  private readonly directory: string;
  constructor(readonly options: SessionOptions, private readonly journal: EventJournal) {
    this.directory = path.join(options.stateDir, 'sessions', this.id);
    Object.assign(this.view, { harness: options.harness, model: options.model, provider: options.provider });
  }
  private event(kind: string, payload: unknown, operationId?: string, process?: ManagedProcess) {
    if (this.options.transient) return undefined;
    return this.journal.append({ kind, payload, sessionId: this.id, operationId, processId: process?.id, attemptId: process?.attempt.id });
  }
  get executionEnvironment() { return this.toolset?.environment; }
  publicView(): SessionView {
    return this.journal.sanitize(this.view) as SessionView;
  }
  async open(): Promise<void> {
    await fs.mkdir(this.directory, { recursive: true, mode: 0o700 });
    if (this.closing) throw new Error('Session closed during startup');
    this.toolset = await createReplToolset({ workspacePath: this.options.workspace,
      toolNames: this.options.tools ?? [], sandbox: this.options.sandbox, network: this.options.network,
      hostConfig: this.options.shell, onEvent: event => {
        if (event.type !== 'tool_call') this.event('runtime', event);
      } });
    if (this.closing) { await this.toolset.dispose(); throw new Error('Session closed during startup'); }
    if (this.options.requireSandbox && !this.toolset.environment.sandboxed) {
      await this.toolset.dispose(); throw new Error('Required sandbox is unavailable.');
    }
    const init: RuntimeInit = {
      protocol: SERVE_PROTOCOL_VERSION, sessionId: this.id, harness: this.options.harness,
      workspace: this.options.workspace,
      // Each worker owns a distinct SDK history root; no shared append/HEAD writers.
      historyDir: path.relative(this.options.workspace, path.join(this.directory, 'history')),
      source: this.options.source, snapshot: this.options.snapshot,
      model: this.options.model, provider: this.options.provider,
      gasLimit: this.options.gasLimit ?? 1_000_000, maxModelCalls: this.options.maxModelCalls ?? 100,
      maxDepth: this.options.maxDepth ?? 3, contextWindow: this.options.contextWindow, compaction: this.options.compaction,
      tools: [...this.toolset.tools].map(([name, tool]) => ({ name, description: tool.description, parameters: tool.parameters })),
      executionBackend: this.toolset.environment.kind, redactions: this.options.redactions ?? [],
      modelCatalog: this.options.modelResolver?.catalog(),
    };
    const workerUrl = import.meta.url.endsWith('.ts') ? new URL('../../dist/serve/session-worker.js', import.meta.url) : new URL('./session-worker.js', import.meta.url);
    if (!existsSync(workerUrl)) throw new Error('Build the SDK before serving: npm run build');
    const worker = new Worker(workerUrl, { workerData: init });
    this.worker = worker;
    const ready = new Promise<void>((resolve, reject) => { this.ready = { resolve, reject }; });
    worker.on('message', (message: FromRuntime) => { void this.receive(message).catch(error => this.interrupt(String(error))); });
    worker.on('error', error => { this.ready?.reject(error); this.interrupt(error.message); });
    worker.on('exit', code => {
      if (!this.closing) { this.ready?.reject(new Error(`Runtime exited (${code})`)); this.interrupt(`Runtime exited (${code})`); }
    });
    const timer = setTimeout(() => this.ready?.reject(new Error('Runtime startup timed out')), this.options.startupTimeoutMs ?? 30000);
    try { await ready; } catch (error) { await this.close(); throw error; }
    finally { clearTimeout(timer); this.ready = undefined; }
    if (this.closing) throw new Error('Session closed during startup');
    this.view.state = 'ready'; this.view.hash = this.spec.hash;
    try { await this.persist(); } catch (error) { await this.close(); throw error; }
    this.event('session_created', this.publicView());
  }
  private async receive(message: FromRuntime): Promise<void> {
    if ((this.closing || this.view.state === 'interrupted' || this.view.state === 'closed') && (message.type === 'event' || message.type === 'processes')) return;
    if (message.type === 'ready') { this.spec = message.spec; this.ready?.resolve(); return; }
    if (message.type === 'fatal') { this.ready?.reject(new Error(message.error)); this.interrupt(message.error); return; }
    if (message.type === 'result') {
      const pending = this.pending.get(message.id); if (!pending) return;
      this.pending.delete(message.id); clearTimeout(pending.timer);
      if (message.error) pending.reject(new Error(message.error)); else pending.resolve(message.value);
      return;
    }
    if (message.type === 'abortNeed') { this.needs.get(message.id)?.abort(); return; }
    if (message.type === 'need') { await this.serviceNeed(message); return; }
    if (message.type === 'processes') {
      const json = JSON.stringify(message.processes);
      if (json !== this.processesJson) {
        this.processesJson = json;
        this.view.processes = message.processes.map(info => {
          const managed = this.managed.find(item => pidKey(item.attempt.pid) === pidKey(info.pid));
          return { ...info, processId: managed?.id, attemptId: managed?.attempt.id };
        });
        this.event('processes', this.view.processes);
      }
      return;
    }
    if (message.kind === 'process_event') {
      const event = message.payload as ProcessEvent;
      const managed = this.managed.find(item => pidKey(item.attempt.pid) === pidKey(event.pid));
      if (!managed) {
        const pending = this.unregisteredEvents.get(pidKey(event.pid)) ?? [];
        if (pending.length < 20) pending.push(event);
        this.unregisteredEvents.set(pidKey(event.pid), pending);
        return;
      }
      if (managed && event.state) managed.state = event.state;
      if (managed && event.type === 'exited') {
        managed.attempt.finishedAt = new Date().toISOString(); managed.attempt.reason = event.reason;
        if (event.state === 'done') managed.desiredState = 'stopped';
        await this.saveProcesses();
        try {
          const entries = await this.call('processTrace', managed.attempt.pid, 2000) as unknown[];
          await atomicJson(path.join(this.directory, `trace-${managed.id}.json`), this.journal.sanitize({ entries, capture: 'enabled', partial: false, truncated: entries.length >= 10000, snapshot: this.spec.hash, at: new Date().toISOString() }));
        } catch { /* Process trace unavailable; do not invent one. */ }
      }
      this.event(message.kind, message.payload, undefined, managed);
    } else {
      if (message.kind === 'input') this.view.inputs.push(message.payload as SessionView['inputs'][number]);
      if (message.kind === 'input_closed') this.view.inputs = this.view.inputs.filter(input => input.id !== (message.payload as { id: string }).id);
      if (message.kind === 'runtime') {
        const event = message.payload as { type: string; form?: FormEventPayload; usage?: { inputTokens?: number; outputTokens?: number } };
        if (event.form) {
          const old = this.view.forms.find(form => form.formId === event.form!.formId);
          this.view.forms = this.view.forms.filter(form => form.formId !== event.form!.formId);
          if (event.form.op !== 'close') this.view.forms.push({ ...old, ...event.form });
        }
      }
      if (message.kind === 'operation_finished') {
        this.clearOperationTimers();
        try {
          const entries = await this.call('trace', undefined, 2000) as unknown[];
          await atomicJson(path.join(this.directory, 'trace.json'), this.journal.sanitize({ entries, capture: 'enabled', partial: false, truncated: entries.length >= 10000, snapshot: this.spec.hash, at: new Date().toISOString() }));
        } catch { /* A later explicit trace query can retry. */ }
        this.view.operation = undefined;
        this.view.suspended = Boolean((message.payload as { suspended?: boolean }).suspended);
        await this.persist();
        await this.journal.flush();
      }
      this.event(message.kind, message.payload, message.operationId);
      if (message.kind === 'operation_finished') await this.journal.flush();
    }
  }
  private async serviceNeed(message: Extract<FromRuntime, { type: 'need' }>) {
    const controller = new AbortController(); this.needs.set(message.id, controller);
    try {
      if (this.closing || this.view.state === 'interrupted' || this.view.state === 'closed') throw new Error('Session is unavailable');
      let result: unknown;
      if (message.kind === 'launch') {
        const launch = message.payload as ProcessLaunch;
        if (this.managed.length >= 1000) throw new Error('Managed-process history limit reached; open a fresh session');
        const item: ManagedProcess = { id: `p_${randomUUID()}`, sessionId: this.id, name: launch.options.name ?? launch.goal.slice(0, 80),
          desiredState: 'running', state: 'runnable',
          launch: { ...launch, deploymentHash: this.spec.hash, model: this.options.model, provider: this.options.provider, tools: [...this.toolset!.tools.keys()],
            policy: { gasLimit: this.options.gasLimit ?? 1_000_000, maxModelCalls: this.options.maxModelCalls ?? 100, maxDepth: this.options.maxDepth ?? 3, contextWindow: this.options.contextWindow, compaction: this.options.compaction, executionBackend: this.toolset!.environment.kind } },
          attempt: { id: `a_${randomUUID()}`, pid: launch.pid, startedAt: new Date().toISOString() } };
        this.managed.push(item);
        await this.saveProcesses(); // A failed registration must prevent execution.
        this.event('process_registered', { id: item.id, name: item.name, attempt: item.attempt }, undefined, item);
        for (const event of this.unregisteredEvents.get(pidKey(launch.pid)) ?? []) this.event('process_event', event, undefined, item);
        this.unregisteredEvents.delete(pidKey(launch.pid)); this.processesJson = '';
        result = null;
      } else if (message.kind === 'resolveModel') {
        if (!this.options.modelResolver) throw new Error('Model switching is not configured');
        result = await this.options.modelResolver.resolve(message.payload as import('../types.js').ModelSpec);
      } else if (message.kind === 'model') {
        const payload = message.payload as ModelPayload;
        const complete = () => this.options.backend.complete({ ...payload, signal: controller.signal,
          onText: text => this.worker?.postMessage({ type: 'chunk', id: message.id, kind: 'text', text }),
          onReasoning: text => this.worker?.postMessage({ type: 'chunk', id: message.id, kind: 'reasoning', text }),
        });
        result = await complete();
        const usage = (result as LLMBackendResponse).usage;
        if (usage) {
          this.view.usage.inputTokens += usage.inputTokens; this.view.usage.outputTokens += usage.outputTokens;
          this.event('usage', { usage, model: payload.target?.id ?? this.options.model, totals: this.view.usage });
        }
      } else {
        const payload = message.payload as { name: string; args: Record<string, unknown> };
        const tool = this.toolset?.tools.get(payload.name);
        if (!tool) throw new Error('Unsupported host tool');
        result = await tool.execute(payload.args, { signal: controller.signal });
      }
      if (!controller.signal.aborted) this.worker?.postMessage({ type: 'resolve', id: message.id, value: result });
    } catch (error) { this.worker?.postMessage({ type: 'resolve', id: message.id, error: String(error) }); }
    finally { this.needs.delete(message.id); }
  }
  async call(method: Extract<import('./protocol.js').ToRuntime, { type: 'command' }>['method'], args?: unknown, timeoutMs = 10000, id = randomUUID()): Promise<unknown> {
    if (!this.worker) throw new Error('Session runtime is unavailable');
    return new Promise((resolve, reject) => {
      const timer = setTimeout(() => { this.pending.delete(id); reject(new Error(`${method} timed out; execution may still be active`)); }, timeoutMs);
      this.pending.set(id, { resolve, reject, timer });
      this.worker!.postMessage({ type: 'command', id, method, args });
    });
  }
  startOperation(op: Operation): string {
    if (this.closing || this.view.state !== 'ready') throw new Error('Session is not ready');
    if (this.view.operation) throw new Error('Session is busy');
    if (this.view.suspended && op.kind !== 'resume') throw new Error('Resume the suspension or open a new session');
    if (op.kind === 'resume' && !this.view.suspended) throw new Error('No pending suspension');
    if (op.kind === 'chat' && this.spec.shell?.kind !== 'agent') throw new Error('This is a workflow-only shell');
    if (op.kind === 'workflow') {
      const entry = this.spec.shell?.workflows.find(item => item.name === op.name);
      if (!entry) throw new Error('Unknown workflow');
      workInvocation(entry, op.inputs);
    }
    const id = randomUUID();
    this.view.operation = { id, kind: op.kind };
    this.event('operation_started', op, id);
    this.operationTimer = setTimeout(() => { void this.cancel(id); }, this.options.operationTimeoutMs ?? 600000);
    void this.call('operation', op, (this.options.operationTimeoutMs ?? 600000) + 15000, id).catch(error => {
      if (this.view.operation?.id === id) this.interrupt(String(error));
    });
    return id;
  }
  async cancel(operationId: string): Promise<void> {
    if (this.view.operation?.id !== operationId) throw new Error('Operation is no longer current');
    this.worker?.postMessage({ type: 'command', id: randomUUID(), method: 'cancel' });
    if (!this.cancelTimer) this.cancelTimer = setTimeout(() => this.interrupt('Cancellation required terminating the session runtime; its processes were also interrupted.'), 2000);
  }
  private clearOperationTimers() {
    if (this.operationTimer) clearTimeout(this.operationTimer);
    if (this.cancelTimer) clearTimeout(this.cancelTimer);
    this.operationTimer = undefined; this.cancelTimer = undefined;
  }
  managedProcess(id: string): ManagedProcess {
    const process = this.managed.find(item => item.id === id);
    if (!process) throw new Error('Unknown process in this session');
    return process;
  }
  async stopProcess(id: string): Promise<void> {
    const process = this.managedProcess(id);
    process.desiredState = 'stopped'; await this.saveProcesses();
    this.event('process_stop_requested', { id: process.id }, undefined, process);
    try { await this.call('stopProcess', process.attempt.pid, 2000); }
    catch { this.interrupt('Process stop required terminating this session and its sibling processes.'); }
  }
  private saveProcesses(): Promise<void> {
    const snapshot = structuredClone(this.managed);
    this.view.managedProcesses = snapshot.map(({ launch: _launch, ...item }) => item);
    const write = this.processWrites.catch(() => undefined).then(() => atomicJson(path.join(this.directory, 'processes.json'), { v: 1, processes: snapshot }));
    this.processWrites = write; return write;
  }
  private metadataWrites: Promise<void> = Promise.resolve();
  private persist() {
    if (this.options.transient) return Promise.resolve();
    const snapshot = this.publicView();
    const write = this.metadataWrites.catch(() => undefined).then(() => atomicJson(path.join(this.directory, 'session.json'), snapshot));
    this.metadataWrites = write;
    return write;
  }
  async rename(title: string) { this.view.title = title.trim().slice(0, 120) || 'Work session'; await this.persist(); this.event('session_updated', this.publicView()); }
  interrupt(reason: string) {
    if (this.closing || this.view.state === 'interrupted' || this.view.state === 'closed') return;
    this.view.state = 'interrupted'; this.clearOperationTimers();
    const operationId = this.view.operation?.id; this.view.operation = undefined;
    this.view.inputs = []; this.view.forms = [];
    this.view.processes = this.view.processes.map(info => ({ ...info, state: ['done', 'crashed', 'killed'].includes(info.state) ? info.state : 'interrupted' }));
    for (const item of this.managed) if (!['done', 'crashed', 'killed'].includes(item.state)) {
      item.state = 'interrupted'; item.attempt.finishedAt ??= new Date().toISOString(); item.attempt.reason ??= reason;
    }
    for (const controller of this.needs.values()) controller.abort();
    for (const pending of this.pending.values()) { clearTimeout(pending.timer); pending.reject(new Error(reason)); }
    this.pending.clear();
    this.event('session_interrupted', { reason }, operationId);
    const worker = this.worker; this.worker = undefined;
    void worker?.terminate();
    void this.saveProcesses().catch(() => undefined); void this.persist().catch(() => undefined);
  }
  close(): Promise<void> {
    return this.closePromise ??= this.closeRuntime();
  }
  private async closeRuntime(): Promise<void> {
    this.closing = true; this.clearOperationTimers();
    this.ready?.reject(new Error('Session closed during startup'));
    for (const controller of this.needs.values()) controller.abort();
    for (const process of this.managed) process.desiredState = 'stopped';
    if (this.worker) {
      try { await this.call('dispose', undefined, 2000); } catch { /* hard fallback */ }
      await this.worker.terminate(); this.worker = undefined;
    }
    for (const pending of this.pending.values()) { clearTimeout(pending.timer); pending.reject(new Error('Session closed')); }
    this.pending.clear();
    await this.toolset?.dispose();
    this.view.state = 'closed'; this.view.operation = undefined; this.view.inputs = []; this.view.forms = [];
    this.view.processes = this.view.processes.map(info => ({ ...info, state: ['done', 'crashed', 'killed'].includes(info.state) ? info.state : 'interrupted' }));
    for (const item of this.managed) if (!['done', 'crashed', 'killed'].includes(item.state)) {
      item.state = 'interrupted'; item.attempt.finishedAt ??= new Date().toISOString(); item.attempt.reason ??= 'Session closed';
    }
    await this.saveProcesses(); await this.persist();
    this.event('session_closed', this.publicView()); await this.journal.flush();
  }
}
