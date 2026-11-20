import { parentPort, workerData } from 'node:worker_threads';
import { randomUUID } from 'node:crypto';
import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import { createHarnessRepl, type HarnessRepl } from '../repl/index.js';
import { actionsOf, validateValues } from '../forms/spec.js';
import type { LLMBackend, LLMBackendRequest, LLMBackendResponse, ToolDefinition, FormSubmitPayload } from '../types.js';
import { SERVE_PROTOCOL_VERSION, type RuntimeInit, type ToRuntime, type FromRuntime, type Operation } from './protocol.js';
import type { Pid } from '../repl/processes.js';

const port = parentPort!;
const init = workerData as RuntimeInit;
const post = (message: FromRuntime) => port.postMessage(message);
const pending = new Map<string, { resolve: (value: unknown) => void; reject: (error: Error) => void; request?: LLMBackendRequest }>();
const inputs = new Map<string, (value?: string) => void>();
let repl: HarnessRepl;
let operation: { id: string; controller: AbortController } | undefined;
const emit = (kind: string, payload: unknown, operationId = operation?.id) => post({ type: 'event', kind, payload, operationId });

function need(kind: 'model' | 'tool' | 'launch' | 'resolveModel', payload: unknown, signal?: AbortSignal, request?: LLMBackendRequest): Promise<unknown> {
  if (signal?.aborted) return Promise.reject(new Error('Cancelled'));
  const id = randomUUID();
  return new Promise((resolve, reject) => {
    const abort = () => { post({ type: 'abortNeed', id }); pending.delete(id); reject(new Error('Cancelled')); };
    signal?.addEventListener('abort', abort, { once: true });
    pending.set(id, { request, resolve: value => { signal?.removeEventListener('abort', abort); resolve(value); }, reject: error => { signal?.removeEventListener('abort', abort); reject(error); } });
    post({ type: 'need', id, kind, payload });
  });
}
const backend: LLMBackend = { complete: request => {
  const { signal, onText: _text, onReasoning: _reasoning, ...payload } = request;
  return need('model', payload, signal, request) as Promise<LLMBackendResponse>;
} };

async function start() {
  if (init.protocol !== SERVE_PROTOCOL_VERSION) throw new Error('Incompatible serve worker build; rebuild the SDK.');
  const tools = new Map<string, ToolDefinition>(init.tools.map(tool => [tool.name, {
    ...tool, execute: (args, context) => need('tool', { name: tool.name, args }, context?.signal),
  }]));
  repl = await createHarnessRepl({
    mode: 'work', origin: 'web', harness: init.harness, sessionId: init.sessionId,
    resume: init.resume, sessionKind: init.sessionKind === 'workflow' ? 'workflow-run' : 'conversation',
    workspacePath: init.workspace, harnessSnapshot: init.snapshot, autoLoadHarness: false,
    model: init.model, provider: init.provider, llmBackend: backend, tools,
    executionBackend: init.executionBackend, gasLimit: init.gasLimit,
    maxModelCalls: init.maxModelCalls, maxDepth: init.maxDepth, contextWindow: init.contextWindow, compaction: init.compaction,
    modelResolver: init.modelCatalog ? {
      catalog: () => init.modelCatalog!, describe: () => init.modelCatalog!.slice(0, 12).map(item => item.model).join(', '),
      resolve: spec => need('resolveModel', spec) as Promise<import('../types.js').ResolvedModel>,
    } : undefined,
    trace: true, history: { dir: init.historyDir, trace: 'off', maxSessions: 10000, redact: init.redactions },
    onProcessLaunch: launch => need('launch', launch).then(() => undefined),
    validateWorkInputs: async (entry, values) => {
      for (const input of entry.inputs) if (input.type === 'file') {
        const file = await fs.realpath(path.resolve(init.workspace, String(values[input.name])));
        const relative = path.relative(init.workspace, file);
        if (relative === '..' || relative.startsWith('..' + path.sep) || path.isAbsolute(relative)) throw new Error('File input escapes the workspace through a symlink');
        if (!(await fs.stat(file)).isFile()) throw new Error('File input must name an existing workspace file');
      }
    },
    onInput: (prompt, choices, signal) => {
      const id = randomUUID();
      return new Promise(resolve => {
        const finish = (value?: string) => { inputs.delete(id); signal?.removeEventListener('abort', abort); emit('input_closed', { id }); resolve(value); };
        const abort = () => finish();
        inputs.set(id, finish);
        signal?.addEventListener('abort', abort, { once: true });
        emit('input', { id, prompt, choices });
        if (signal?.aborted) finish();
      });
    },
  });
  if (init.resume) await repl.session.clearSuspension(); // Old live handles/continuations are not checkpointed.
  // Callback and iterator can contain the same form event: the iterator is the
  // single transport source; process forms remain unsupported by the SDK.
  if (init.source !== undefined) {
    const loaded = await repl.session.loadCode(init.source);
    if (loaded.error) throw new Error(loaded.error);
  }
  const spec = await repl.workSpec();
  if (spec.status !== 'ready' || !spec.shell) throw new Error(spec.diagnostics.join('\n') || 'A valid Work shell/1 is required.');
  repl.session.setProcessEventSink(event => emit('process_event', event, undefined));
  post({ type: 'ready', spec, model: init.model });
  const poll = setInterval(() => post({ type: 'processes', processes: repl.session.processes() }), 500);
  poll.unref();
}

async function command(message: Extract<ToRuntime, { type: 'command' }>) {
  const { id, method, args } = message;
  const value = args as Record<string, unknown> | undefined;
  switch (method) {
    case 'operation': {
      if (operation) throw new Error('Session is busy');
      const op = args as Operation;
      operation = { id, controller: new AbortController() };
      const signal = operation.controller.signal;
      let failed = false;
      let status: string = 'completed';
      try {
        const events = op.kind === 'chat' ? repl.prompt(op.text, { signal })
          : op.kind === 'workflow' ? repl.runWorkflow(op.name, op.inputs, { signal })
          : repl.resumeSuspension({ signal });
        for await (const event of events) {
          if (event.type === 'error' && event.frameKind !== 'nested') failed = true;
          if (event.workflow) status = event.workflow.result.status;
          if (event.type === 'suspend') status = 'suspended';
          emit('runtime', event, id);
        }
        if (op.kind === 'workflow' && status === 'completed') { failed = true; emit('runtime', { type: 'error', content: 'Workflow ended without a result.' }, id); }
      } catch (error) { failed = true; emit('runtime', { type: 'error', content: String(error) }, id); }
      finally {
        emit('operation_finished', { status: signal.aborted ? 'cancelled' : failed ? 'failed' : status, suspended: Boolean(await repl.suspension()) }, id);
        operation = undefined;
      }
      return null;
    }
    case 'cancel': operation?.controller.abort(); return null;
    case 'input': {
      const finish = inputs.get(String(value?.inputId));
      if (!finish) throw new Error('Input request is no longer active');
      finish(value?.answer === undefined ? undefined : String(value.answer)); return null;
    }
    case 'form': {
      const formId = String(value?.formId);
      const form = repl.session.formRegistry().get(formId);
      const change = value?.change as FormSubmitPayload;
      if (!form || form.state !== 'open' || form.revision !== change.revision) throw new Error('Form is closed or stale; refresh it.');
      if (!actionsOf(form.spec).some(action => action.name === change.action)) throw new Error('Unknown form action');
      if (change.action !== 'cancel' && validateValues(form.spec, change.values ?? {}).length) throw new Error('Invalid form values');
      if (!repl.session.submitForm(formId, change)) throw new Error('Form is no longer active');
      return null;
    }
    case 'trace': return (await repl.trace()).slice(-10000);
    case 'processTrace': return (await repl.session.processTrace(args as Pid)).slice(-10000);
    case 'stopProcess': await repl.session.stopProcess(args as Pid); return null;
    case 'diagram': {
      const spec = await repl.workSpec();
      const entry = String(value?.entry);
      if (!spec.shell || ![...spec.shell.workflows, ...spec.shell.tools].some(item => item.goal === entry)) throw new Error('Diagram entry must be a declared workflow or tool');
      return repl.diagram(entry, value?.mode === 'spec' ? 'spec' : 'presentation');
    }
    case 'dispose':
      operation?.controller.abort();
      for (const finish of inputs.values()) finish();
      await repl.dispose(); return null;
  }
}

// Accept replies during initialization: launch/model/input handshakes can be
// awaited by the SDK while it is loading.
port.on('message', (message: ToRuntime) => {
  if (message.type === 'resolve') {
    const item = pending.get(message.id); if (!item) return;
    pending.delete(message.id);
    if (message.error) item.reject(new Error(message.error)); else item.resolve(message.value);
  } else if (message.type === 'chunk') {
    const request = pending.get(message.id)?.request;
    if (message.kind === 'text') request?.onText?.(message.text); else request?.onReasoning?.(message.text);
  } else {
    void command(message).then(value => post({ type: 'result', id: message.id, value }), error => post({ type: 'result', id: message.id, error: String(error) }));
  }
});
void start().catch(error => post({ type: 'fatal', error: String(error) }));
