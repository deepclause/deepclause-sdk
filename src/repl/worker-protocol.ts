/**
 * Message protocol between the main thread and a process worker (L2).
 *
 * See `docs/DML_REPL_PROCESSES_SPEC.md` §6.3. Capability requests (`need`) always
 * originate in the worker and are serviced on the main thread through the
 * `CapabilityBroker`, so a worker never holds credentials or policy.
 */

import type { ProcessEvent, ProcessInfo, Pid, SpawnOptions } from './processes.js';
import type { ProcessRequestPayload, ProcessRequestResult } from '../runner.js';
import type { ToolPolicy } from '../types.js';

/**
 * Bumped whenever the worker's expectations of the main change (message shapes,
 * init fields). The worker loads from `dist`, so editing `src` without
 * `npm run build` runs old worker code against a new main; the symptom used to be
 * silently empty child sessions rather than an error. The handshake in
 * `startProcessWorker` turns that into a clear failure.
 */
export const WORKER_PROTOCOL_VERSION = 5;

/** One tool descriptor sent to the worker so it can build a proxy. */
export interface WorkerToolDescriptor {
  name: string;
  description: string;
  parameters: Record<string, unknown>;
}

export interface WorkerInitData {
  /** Must equal `WORKER_PROTOCOL_VERSION`; a mismatch means a stale worker build. */
  protocolVersion?: number;
  workspacePath?: string;
  sessionId: string;
  harnessText: string;
  harnessModules?: import('./session.js').HarnessModuleSource[];
  workflowOnly?:boolean;
  harnessVersion?: string;
  model: string;
  provider: string;
  temperature?: number;
  maxTokens?: number;
  trace?: boolean;
  gasLimit?: number;
  maxModelCalls?: number;
  registerLaunches?: boolean;
  modelCatalog?: import('./model-resolver.js').ModelCatalogEntry[];
  toolPolicy: ToolPolicy | null;
  tools: WorkerToolDescriptor[];
}

export type MainToWorker =
  | { type: 'spawn'; requestId: number; goal: string; options: SpawnOptions; harnessText?: string; harnessVersion?: string; harnessModules?:import('./session.js').HarnessModuleSource[] }
  | { type: 'send'; to: Pid | string; message: unknown }
  | { type: 'stop'; requestId: number; target: Pid | string; reason: unknown }
  | { type: 'register'; name: string; pid: Pid }
  | { type: 'processes'; requestId: number }
  | { type: 'trace'; requestId: number; pid: Pid }
  | { type: 'foreground'; requestId: number; request: ProcessRequestPayload; harnessText?: string; harnessVersion?: string; harnessModules?:import('./session.js').HarnessModuleSource[] }
  | { type: 'call'; requestId: number; to: Pid | string; message: string; timeoutMs: number }
  | { type: 'resolve'; requestId: number; ok: true; result: unknown }
  | { type: 'resolve'; requestId: number; ok: false; error: string }
  | { type: 'stream'; requestId: number; kind: 'text' | 'reasoning'; chunk: string }
  | { type: 'dispose'; requestId: number };

export type WorkerToMain =
  | { type: 'ready' }
  | { type: 'fatal'; error: string }
  | { type: 'event'; event: ProcessEvent }
  | { type: 'spawn_result'; requestId: number; pid?: Pid; error?: string }
  | { type: 'stop_result'; requestId: number }
  | { type: 'processes_result'; requestId: number; processes: ProcessInfo[] }
  | { type: 'trace_result'; requestId: number; trace: import('../types.js').TraceEntry[]; error?: string }
  | { type: 'foreground_result'; requestId: number; ok: true; result: ProcessRequestResult }
  | { type: 'foreground_result'; requestId: number; ok: false; error: string }
  | { type: 'call_result'; requestId: number; value?: string; error?: string }
  | { type: 'cancel_need'; requestId: number }
  | { type: 'need'; requestId: number; kind: 'model' | 'tool' | 'input' | 'launch' | 'resolveModel' | 'agentInbox'; payload: unknown }
  | { type: 'disposed'; requestId: number };
