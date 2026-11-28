import type { Pid } from './processes.js';

export interface AgentInboxPolicy { enabled?: boolean; maxPending?: number; maxAutoTurns?: number; workflowMessages?: boolean }
export interface AgentMessage {
  id: string; text: string; data: Record<string, unknown>; key?: string;
  sender: { pid?: Pid; name: string; agent?: {sessionId:string;operationId:string}; workflow?: { runId: string; name: string; revision?: string; scheduleId?: string } }; acceptedAt: string;
  status: 'pending' | 'running' | 'completed' | 'failed' | 'interrupted' | 'cancelled';
}
export interface AgentInboxSnapshot {
  version: 1; hash: string; paused?: string; autoTurns: number;
  messages: AgentMessage[]; accepted: number[];
}
export interface AgentInboxStore {
  read(): Promise<unknown>;
  write(snapshot: AgentInboxSnapshot): Promise<void>;
}
export interface AgentInboxStatus { pending: number; paused?: string; autoTurns: number }

/** Data only: neither provider records, executable Prolog nor arbitrary object graphs. */
export function validateAgentMessage(value: unknown): { text: string; data: Record<string, unknown>; key?: string } {
  function check(v: unknown, depth: number): void {
    if (depth > 32) throw new Error('agent_message_too_deep');
    if (v === null || typeof v === 'string' || typeof v === 'boolean') return;
    if (typeof v === 'number' && Number.isFinite(v) && (!Number.isInteger(v) || Number.isSafeInteger(v))) return;
    if (!v || typeof v !== 'object' || (!Array.isArray(v) && Object.getPrototypeOf(v) !== Object.prototype && Object.getPrototypeOf(v) !== null)) throw new Error('invalid_agent_message');
    for (const item of Object.values(v)) check(item, depth + 1);
  }
  check(value, 0);
  if (new TextEncoder().encode(JSON.stringify(value)).length > 16384) throw new Error('agent_message_too_large');
  const message = value as { text?: unknown; data?: unknown; key?: unknown };
  if (!message || typeof message.text !== 'string' || !message.text.trim() || Object.keys(message).some(key => !['text', 'data', 'key'].includes(key))) throw new Error('invalid_agent_message');
  if (message.key !== undefined && (typeof message.key !== 'string' || !message.key || message.key.length > 128)) throw new Error('invalid_agent_message_key');
  if (message.data !== undefined && (!message.data || typeof message.data !== 'object' || Array.isArray(message.data))) throw new Error('invalid_agent_message_data');
  return structuredClone({ text: message.text, data: message.data ?? {}, ...(message.key ? { key: message.key } : {}) }) as ReturnType<typeof validateAgentMessage>;
}

export function validSender(sender: AgentMessage['sender']): boolean {
  const bounded = (v: unknown) => typeof v === 'string' && v.length > 0 && v.length <= 256;
  if (!sender || typeof sender.name !== 'string' || sender.name.length > 120) return false;
  if(sender.agent)return !sender.pid && !sender.workflow && bounded(sender.agent.sessionId) && bounded(sender.agent.operationId);
  if (sender.workflow) return !sender.pid && bounded(sender.workflow.runId) && bounded(sender.workflow.name) && (sender.workflow.revision === undefined || bounded(sender.workflow.revision)) && (sender.workflow.scheduleId === undefined || bounded(sender.workflow.scheduleId));
  return !!sender.pid && [sender.pid.node, sender.pid.session, sender.pid.id].every(bounded);
}

export function agentMessageSource(message:AgentMessage):'workflow'|'agent'|'process'{return message.sender.workflow ? 'workflow' : message.sender.agent ? 'agent' : 'process';}

/** One serial writer, separate from conversation snapshots. Acknowledgement follows commit. */
export class AgentInbox {
  private state: AgentInboxSnapshot;
  private chain: Promise<unknown> = Promise.resolve();
  private closed = false;
  private constructor(private store: AgentInboxStore, hash: string, private policy: AgentInboxPolicy) {
    this.state = { version: 1, hash, autoTurns: 0, messages: [], accepted: [] };
  }
  static async open(store: AgentInboxStore, hash: string, policy: AgentInboxPolicy, required = false): Promise<AgentInbox> {
    if (policy.enabled === false) throw new Error('agent_inbox_disabled');
    for (const limit of [policy.maxPending, policy.maxAutoTurns]) if (limit !== undefined && (!Number.isSafeInteger(limit) || limit < 1)) throw new Error('Invalid agent inbox policy limit');
    const inbox = new AgentInbox(store, hash, policy);
    const saved = await store.read();
    if (saved !== null && saved !== undefined) {
      const state = saved as AgentInboxSnapshot;
      if (state.version !== 1 || state.hash !== hash || !Array.isArray(state.messages) || state.messages.length > 160 || !Number.isSafeInteger(state.autoTurns) || state.autoTurns < 0 || !Array.isArray(state.accepted) || state.accepted.length > 32 || state.accepted.some(n => !Number.isSafeInteger(n) || n < 0) || (state.paused !== undefined && typeof state.paused !== 'string')) throw new Error('Invalid or incompatible agent inbox snapshot');
      const ids = new Set<string>();
      for (const item of state.messages) {
        validateAgentMessage({ text: item.text, data: item.data, ...(item.key ? { key: item.key } : {}) });
        if (typeof item.id !== 'string' || !item.id || item.id.length > 128 || ids.has(item.id) || !['pending','running','completed','failed','interrupted','cancelled'].includes(item.status) || !validSender(item.sender) || typeof item.sender.name !== 'string' || item.sender.name.length > 120 || typeof item.acceptedAt !== 'string') throw new Error('Invalid agent inbox entry');
        ids.add(item.id);
      }
      inbox.state = structuredClone(state);
      for (const item of inbox.state.messages) if (item.status === 'running') item.status = 'interrupted';
      if (inbox.state.messages.some(item => item.status === 'pending')) inbox.state.paused = 'Restored inbox: send a user message or explicitly resume background delivery';
      await store.write(inbox.state);
    } else {
      if (required) throw new Error('Required agent inbox snapshot is missing; refusing to discard accepted messages');
      await store.write(inbox.state);
    }
    return inbox;
  }
  status(): AgentInboxStatus {
    return { pending: this.state.messages.filter(item => item.status === 'pending').length, paused: this.state.paused, autoTurns: this.state.autoTurns };
  }
  private mutate<T>(fn: (state: AgentInboxSnapshot) => T): Promise<T> {
    const operation = this.chain.then(async () => {
      if (this.closed) throw new Error('agent_inbox_closed');
      const next = structuredClone(this.state); const value = fn(next);
      await this.store.write(next); this.state = next; return value;
    });
    this.chain = operation.catch(() => undefined); return operation;
  }
  post(value: unknown, sender: AgentMessage['sender']): Promise<AgentMessage> {
    const message = validateAgentMessage(value);
    if (!validSender(sender)) throw new Error('invalid_agent_message_sender');
    return this.mutate(state => {
      const previous = message.key && state.messages.find(item => item.key === message.key && JSON.stringify(item.sender.pid ?? item.sender.workflow ?? item.sender.agent) === JSON.stringify(sender.pid ?? sender.workflow ?? sender.agent));
      if (previous) {
        if (previous.text !== message.text || JSON.stringify(previous.data) !== JSON.stringify(message.data)) throw new Error('agent_message_key_conflict');
        return { ...previous };
      }
      if (state.messages.filter(item => item.status === 'pending' || item.status === 'running').length >= Math.min(32, this.policy.maxPending ?? 32)) throw new Error('agent_inbox_full');
      const now = Date.now();state.accepted = state.accepted.filter(time => now - time < 60000);
      if (state.accepted.length >= 32) throw new Error('agent_inbox_rate_limited');
      state.accepted.push(now);
      const item: AgentMessage = { ...message, sender: structuredClone(sender), id: crypto.randomUUID(), acceptedAt: new Date().toISOString(), status: 'pending' };
      state.messages.push(item);
      // Bounded tombstones retain recent deduplication keys, not unlimited traces.
      const terminal = state.messages.filter(item => !['pending','running'].includes(item.status));
      const drop = new Set(terminal.slice(0, Math.max(0, terminal.length - 128)).map(item => item.id));
      state.messages = state.messages.filter(item => !drop.has(item.id)); return { ...item };
    });
  }
  claim(): Promise<AgentMessage | undefined> {
    return this.mutate(state => {
      if (state.paused) return undefined;
      if (state.autoTurns >= Math.min(10, this.policy.maxAutoTurns ?? 10)) { state.paused = 'Autonomous turn limit reached; send a user message or explicitly resume'; return undefined; }
      const item = state.messages.find(item => item.status === 'pending');
      if (!item) return undefined;
      item.status = 'running'; state.autoTurns++; return structuredClone(item);
    });
  }
  finish(id: string, status: 'completed' | 'failed' | 'interrupted'): Promise<void> {
    return this.mutate(state => {
      const item = state.messages.find(item => item.id === id);
      if (!item || item.status !== 'running') throw new Error('agent_message_not_running');
      item.status = status;
      if (status !== 'completed') state.paused = 'Background delivery failed or was cancelled; explicit resume required';
    });
  }
  resume(interruptAbandoned = false): Promise<void> {
    return this.mutate(state => {
      // A failed final checkpoint can leave a claim after its execution has ended.
      // The idle owner may retire it, never replay it or spin on a phantom runner.
      if (interruptAbandoned) for (const item of state.messages) if (item.status === 'running') item.status = 'interrupted';
      delete state.paused; state.autoTurns = 0;
    });
  }
  pause(reason = 'Background delivery paused'): Promise<void> { return this.mutate(state => { state.paused = reason; }); }
  async close(): Promise<void> { await this.chain; this.closed = true; }
}
