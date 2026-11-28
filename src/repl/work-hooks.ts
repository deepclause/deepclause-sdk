/** Work-only hook memory bridge. Full provider records never round-trip through DML text. */
import type { LLMBackendMessage, MemoryMessage } from '../types.js';
import { quotePrologString, toPrologTerm } from './frames.js';

export const HOOK_STATE_MAX_BYTES = 64 * 1024;
export const HOOK_CONTEXT_MAX_BYTES = 8 * 1024 * 1024;
export type WorkHookName = 'on_start' | 'on_message';
export interface WorkHookSnapshot {
  version: 1;
  initialization: 'new' | 'running' | 'ready' | 'failed';
  state: string;
  messages: LLMBackendMessage[];
}
export interface HookMemoryMessage extends MemoryMessage { ref?: string }
export interface HookResult { state: string; action: 'continue' | 'reply' | 'reject' | 'consume'; text: string }

function boundedJson(value: unknown, limit: number): void {
  const seen = new Set<object>();
  function check(item: unknown, depth: number): void {
    if (depth > 100) throw new Error('Hook context exceeds maximum depth');
    if (item === null || item === undefined || typeof item === 'string' || typeof item === 'boolean') return;
    if (typeof item === 'number' && Number.isFinite(item)) return;
    if (typeof item !== 'object' || seen.has(item)) throw new Error('Hook context must contain finite, acyclic JSON data');
    if (!Array.isArray(item) && Object.getPrototypeOf(item) !== Object.prototype && Object.getPrototypeOf(item) !== null) throw new Error('Unsupported native hook context value');
    seen.add(item);
    for (const child of Object.values(item)) check(child, depth + 1);
    seen.delete(item);
  }
  check(value, 0);
  if (new TextEncoder().encode(JSON.stringify(value)).byteLength > limit) throw new Error('Hook context exceeds size limit');
}

export function validateHookSnapshot(value: unknown): WorkHookSnapshot {
  boundedJson(value, HOOK_CONTEXT_MAX_BYTES);
  const data = value as WorkHookSnapshot;
  if (!data || data.version !== 1 || !['new', 'running', 'ready', 'failed'].includes(data.initialization)
    || typeof data.state !== 'string' || new TextEncoder().encode(data.state).byteLength > HOOK_STATE_MAX_BYTES || !Array.isArray(data.messages)) {
    throw new Error('Invalid or unsupported Work hook snapshot');
  }
  for (const message of data.messages) {
    if (!message || !['system', 'user', 'assistant', 'tool'].includes(message.role) || typeof message.content !== 'string'
      || (message.contextOrigin !== undefined && !['hook', 'process', 'workflow', 'agent'].includes(message.contextOrigin))) throw new Error('Invalid Work hook message');
  }
  // Also checks that every tool protocol group is complete and well-formed.
  new HookMemoryBridge(data.messages);
  return structuredClone(data);
}

export function parseHookResult(text: string): HookResult {
  const value = JSON.parse(JSON.parse(text)) as HookResult;
  if (!value || !['continue', 'reply', 'reject', 'consume'].includes(value.action) || typeof value.text !== 'string'
    || typeof value.state !== 'string' || new TextEncoder().encode(value.state).byteLength > HOOK_STATE_MAX_BYTES) throw new Error('Invalid hook result');
  boundedJson(value, HOOK_CONTEXT_MAX_BYTES);
  return value;
}

/** An opaque group is exposed as a stable text projection, never editable native JSON. */
export class HookMemoryBridge {
  private entries: Array<{ ref: string; view: HookMemoryMessage; original: LLMBackendMessage[]; opaque: boolean }> = [];
  constructor(messages: LLMBackendMessage[]) {
    boundedJson(messages, HOOK_CONTEXT_MAX_BYTES);
    for (let i = 0; i < messages.length; i++) {
      const message = messages[i];
      if (message.role === 'tool') throw new Error('Hook context contains an orphan tool result');
      const original = [message];
      if (message.toolCalls?.length) {
        if (message.role !== 'assistant') throw new Error('Invalid tool-call context');
        const pending = new Set<string>();
        for (const call of message.toolCalls) {
          if (!call || typeof call.id !== 'string' || typeof call.name !== 'string' || !call.arguments || typeof call.arguments !== 'object' || Array.isArray(call.arguments) || pending.has(call.id)) throw new Error('Invalid tool-call context');
          pending.add(call.id);
        }
        while (pending.size) {
          const result = messages[++i];
          if (!result || result.role !== 'tool' || !result.toolCallId || !pending.delete(result.toolCallId)) throw new Error('Hook context contains an incomplete tool-call batch');
          original.push(result);
        }
      }
      const ref = `context_${this.entries.length}`;
      const opaque = original.length > 1 || message.providerData !== undefined || !!message.media?.length || !!message.mediaRefs?.length;
      const content = opaque
        ? `[DeepClause ${ref}; preserved context]\n${original.map(entry => `${entry.role}${entry.toolName ? ` (${entry.toolName})` : ''}: ${entry.content}${entry.toolCalls?.length ? `\n[tool calls: ${JSON.stringify(entry.toolCalls)}]` : ''}`).join('\n')}`
        : message.content;
      this.entries.push({ ref, original: structuredClone(original), opaque,
        view: { role: message.role as MemoryMessage['role'], content, ...(message.mediaRefs?.length ? { media: message.mediaRefs } : {}) } });
    }
  }

  seedTerm(): string {
    return `[${this.entries.map(({ ref, view }) => `message{role:${view.role},content:${quotePrologString(view.content)},hook_ref:${quotePrologString(ref)}${view.media ? `,media:${toPrologTerm(view.media)}` : ''}}`).join(',')}]`;
  }

  commit(memory: HookMemoryMessage[]): LLMBackendMessage[] {
    boundedJson(memory, HOOK_CONTEXT_MAX_BYTES);
    if (!Array.isArray(memory)) throw new Error('Invalid hook memory');
    const used = new Set<string>();
    const result: LLMBackendMessage[] = [];
    for (const item of memory) {
      if (!item || !['system', 'user', 'assistant'].includes(item.role) || typeof item.content !== 'string') throw new Error('Invalid hook memory entry');
      // task/N may reserialize memory without extra fields. Exact projections
      // still identify original records; native protocol never comes from text.
      const entry = item.ref !== undefined ? this.entries.find(entry => entry.ref === item.ref)
        : this.entries.find(entry => !used.has(entry.ref) && entry.view.role === item.role && entry.view.content === item.content && JSON.stringify(entry.view.media) === JSON.stringify(item.media));
      if (item.ref !== undefined && (!entry || entry.view.role !== item.role || entry.view.content !== item.content || JSON.stringify(entry.view.media) !== JSON.stringify(item.media))) throw new Error('Cannot modify a preserved hook context reference');
      if (entry) {
        if (used.has(entry.ref)) throw new Error('Duplicate hook context reference');
        used.add(entry.ref); result.push(...structuredClone(entry.original));
      } else {
        result.push({ role: item.role, content: item.content, contextOrigin: 'hook', ...(item.media ? { mediaRefs: item.media } : {}) });
      }
    }
    boundedJson(result, HOOK_CONTEXT_MAX_BYTES);
    return result;
  }
}
