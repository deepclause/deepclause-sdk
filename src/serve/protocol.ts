import type { DMLEvent, FormEventPayload, LLMBackendRequest, LLMBackendResponse, ToolDefinition } from '../types.js';
import type { Pid, ProcessInfo, ProcessLaunch } from '../repl/processes.js';
import type { WorkSnapshot, WorkSpec, WorkResult } from '../work/index.js';

export const SERVE_PROTOCOL_VERSION = 7;
export type CatalogEntry = import('../types.js').ShellWorkflow & { revision: string; workflowId: string; version: number };
export type WorkflowCallEntry = import('../types.js').ShellWorkflow & { revision: string; workflowId?: string; version?: number };
export interface RuntimeInit {
  protocol: number;
  additionalSystemPrompt?:string;
  capabilityContext?: string;
  mode?: 'work' | 'develop';
  agentInboxPolicy?: import('../repl/agent-inbox.js').AgentInboxPolicy;
  sessionId: string;
  harness: string;
  workspace: string;
  historyDir: string;
  snapshot?: WorkSnapshot;
  source?: string;
  workflowOnly?:boolean;
  harnessModules?:import('../repl/session.js').HarnessModuleSource[];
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
export interface ChatAttachment { path: string; name: string; size: number; mimeType?: string }
export type Operation = { kind: 'chat'; text: string; attachments?: ChatAttachment[] } | { kind: 'workflow'; name: string; inputs: Record<string, unknown> } | { kind: 'test'; name: string; inputs: Record<string, unknown> } | { kind: 'resume' } | { kind: 'inbox' };
export type ToRuntime =
  | { type: 'command'; id: string; method: 'operation' | 'cancel' | 'form' | 'input' | 'trace' | 'processTrace' | 'stopProcess' | 'diagram' | 'inboxControl' | 'agentDeliver' | 'source' | 'workflowCopy' | 'renameWorkflow' | 'replaceSource' | 'agentSettings' | 'dispose'; args?: unknown }
  | { type: 'resolve'; id: string; value?: unknown; error?: string }
  | { type: 'chunk'; id: string; kind: 'text' | 'reasoning'; text: string };
export type FromRuntime =
  | { type: 'ready'; spec: WorkSpec; model: string }
  | { type: 'result'; id: string; value?: unknown; error?: string }
  | { type: 'event'; kind: string; payload: unknown; operationId?: string }
  | { type: 'processes'; processes: ProcessInfo[] }
  | { type: 'need'; id: string; kind: 'model' | 'tool' | 'launch' | 'resolveModel' | 'commit' | 'workflow'; payload: unknown }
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
  summary?: string;
  /** Effective registry/backend report, refreshed when the runtime opens. */
  capabilityReport?: string;
  additionalSystemPrompt?:string;
  allowMessages?:boolean;
  mode?: 'work' | 'develop';
  template?: 'workflow-results';
  authoring?: { workflowId: string; baseRevision?: string; version?: number; error?: string; deploymentName?:string;format?:'workflow-v1' };
  titleSource?: 'default' | 'auto' | 'user' | 'workflow';
  naming?: 'pending' | 'idle' | 'failed';
  chatTurns?: number;
  backgroundMessages?: number;
  workflow?: { name: string; revision?: string; workflowId?: string; version?: number; scheduleId?: string; fileInputs?: Array<{name:string;original:string;path:string;sha256:string;size:number}>; inputs?: Record<string, unknown>; status: string; finishedAt?: string; result?: WorkResult; legacy?: boolean };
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
  inbox?: import('../repl/agent-inbox.js').AgentInboxStatus;
  usage: { inputTokens: number; outputTokens: number };
  managedProcesses: Array<Omit<ManagedProcess, 'launch'>>;
}
export type RuntimeEvent = DMLEvent;
