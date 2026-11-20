import type { DMLEvent, FormEventPayload, LLMBackendRequest, LLMBackendResponse, ToolDefinition } from '../types.js';
import type { Pid, ProcessInfo, ProcessLaunch } from '../repl/processes.js';
import type { WorkSnapshot, WorkSpec, WorkResult } from '../work/index.js';

export const SERVE_PROTOCOL_VERSION = 2;
export interface RuntimeInit {
  protocol: number;
  sessionId: string;
  harness: string;
  workspace: string;
  historyDir: string;
  snapshot?: WorkSnapshot;
  source?: string;
  resume?: boolean;
  sessionKind?: 'agent' | 'workflow';
  model: string;
  provider: 'openai' | 'anthropic' | 'google' | 'openrouter';
  gasLimit: number;
  maxModelCalls: number;
  maxDepth: number;
  contextWindow?: number;
  compaction?: import('../repl/index.js').HarnessReplOptions['compaction'];
  tools: Array<Pick<ToolDefinition, 'description' | 'parameters'> & { name: string }>;
  executionBackend: import('../system/runtime/shell-manager.js').ExecutionBackendKind;
  redactions: string[];
  modelCatalog?: import('../repl/model-resolver.js').ModelCatalogEntry[];
}
export type Operation = { kind: 'chat'; text: string } | { kind: 'workflow'; name: string; inputs: Record<string, unknown> } | { kind: 'resume' };
export type ToRuntime =
  | { type: 'command'; id: string; method: 'operation' | 'cancel' | 'form' | 'input' | 'trace' | 'processTrace' | 'stopProcess' | 'diagram' | 'dispose'; args?: unknown }
  | { type: 'resolve'; id: string; value?: unknown; error?: string }
  | { type: 'chunk'; id: string; kind: 'text' | 'reasoning'; text: string };
export type FromRuntime =
  | { type: 'ready'; spec: WorkSpec; model: string }
  | { type: 'result'; id: string; value?: unknown; error?: string }
  | { type: 'event'; kind: string; payload: unknown; operationId?: string }
  | { type: 'processes'; processes: ProcessInfo[] }
  | { type: 'need'; id: string; kind: 'model' | 'tool' | 'launch' | 'resolveModel'; payload: unknown }
  | { type: 'abortNeed'; id: string }
  | { type: 'fatal'; error: string };
export type ModelPayload = Omit<LLMBackendRequest, 'signal' | 'onText' | 'onReasoning'>;
export type NeedResult = LLMBackendResponse | unknown;
export interface EventRecord {
  v: 1;
  seq: number;
  time: string;
  sessionId?: string;
  operationId?: string;
  processId?: string;
  attemptId?: string;
  kind: string;
  payload: unknown;
}
export interface ManagedProcess {
  id: string;
  sessionId: string;
  name: string;
  desiredState: 'running' | 'stopped';
  state: string;
  launch: ProcessLaunch & {
    deploymentHash: string; model: string; provider: RuntimeInit['provider']; tools: string[];
    policy: { gasLimit: number; maxModelCalls: number; maxDepth: number; contextWindow?: number; compaction?: RuntimeInit['compaction']; executionBackend: string };
  };
  attempt: { id: string; pid: Pid; startedAt: string; finishedAt?: string; reason?: unknown };
}
export interface SessionView {
  id: string;
  kind: 'agent' | 'workflow';
  title: string;
  titleSource?: 'default' | 'auto' | 'user' | 'workflow';
  naming?: 'pending' | 'idle' | 'failed';
  chatTurns?: number;
  workflow?: { name: string; inputs?: Record<string, unknown>; status: string; finishedAt?: string; result?: WorkResult; legacy?: boolean };
  continuation?: { at: string; notice: string; lostProcesses: Array<{ id: string; name: string; reason?: unknown }> };
  harness?: string;
  hash?: string;
  model?: string;
  provider?: string;
  state: 'opening' | 'ready' | 'interrupted' | 'closed';
  createdAt: string;
  operation?: { id: string; kind: string };
  processes: Array<Omit<ProcessInfo, 'state'> & { state: ProcessInfo['state'] | 'interrupted'; processId?: string; attemptId?: string }>;
  inputs: Array<{ id: string; prompt: string; choices?: string[] }>;
  forms: FormEventPayload[];
  suspended: boolean;
  usage: { inputTokens: number; outputTokens: number };
  managedProcesses: Array<Omit<ManagedProcess, 'launch'>>;
}
export type RuntimeEvent = DMLEvent;
