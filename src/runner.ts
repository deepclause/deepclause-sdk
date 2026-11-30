/**
 * DML Runner - Executes DML code using SWI-Prolog WASM
 */

import type { SWIPLModule } from './prolog/loader.js';
import type {
  DMLBinding,
  DMLEvent,
  FormEventPayload,
  FrameKind,
  ImageBackend,
  LLMBackendMedia,
  MediaRef,
  MemoryMessage,
  LLMBackend,
  ResolvedModel,
  SchemaField,
  SuspendEventPayload,
  ToolDefinition,
  ToolPolicy,
  TypedVar,
} from './types.js';
import { mountWorkspace } from './prolog/loader.js';
import { runAgentLoop } from './agent.js';
import { takePrologMessages } from './prolog/loader.js';
import { validateToolArguments } from './repl/tool-arguments.js';
import type { FormRegistry } from './forms/registry.js';
import type { FormIssue, FormSpec, JsonObject } from './forms/spec.js';
import { normalizeSpec, validateValues } from './forms/spec.js';
import { judgeAnswersToValues, judgeCacheKey, normalizeJudgeState, parseJudgeQuestions, validateJudgeAnswers, valuesToPrologList } from './judge/marshal.js';
import type { JudgeAnswer, JudgeCapabilities, JudgeSelection, JudgeUsage, JsonValue, JudgeQuestion } from './judge/types.js';
import {
  buildToolCompletionEvent,
  buildToolFailureEvent,
  buildToolStartEvent,
} from './system/runtime/shell-tool-events.js';
import { checkToolPolicy } from './tools.js';
import { generateLlmReply, sampleSingleToken } from './prolog/bridge.js';
import { buildReasoningProviderOptions, type ReasoningType } from './system/config/model-database.js';
import { resolveMediaRefs } from './system/runtime/media.js';
import { resolveMedia } from './visualize/image.js';
import { parseModelSpec, type ModelResolver } from './repl/model-resolver.js';

/**
 * Convert swipl-wasm value to plain JavaScript value
 * Handles PrologString, PrologAtom, PrologList, etc.
 */
export function toJsValue(value: unknown): unknown {
  if (value === null || value === undefined) {
    return value;
  }
  
  // Handle arrays FIRST (before checking toString)
  if (Array.isArray(value)) {
    return value.map(toJsValue);
  }
  
  // Check for swipl-wasm special types with $t marker
  if (typeof value === 'object' && value !== null && '$t' in value) {
    const obj = value as { $t: string; v?: unknown; s?: string };
    switch (obj.$t) {
      case 's': // PrologString
        return obj.v ?? '';
      case 'a': // PrologAtom  
        return obj.v;
      case 'n': // PrologNumber
        return obj.v;
      default:
        return obj.v ?? value;
    }
  }
  
  // Check for toString method (another way swipl-wasm represents strings)
  // But NOT for arrays or plain objects
  if (typeof value === 'object' && value !== null && 
      !Array.isArray(value) && 
      'toString' in value && 
      typeof (value as Record<string, unknown>).toString === 'function') {
    const str = (value as { toString: () => string }).toString();
    // Only return string if it's not the default [object Object]
    if (!str.startsWith('[object ')) {
      return str;
    }
  }
  
  // Handle plain objects (recursively convert)
  if (typeof value === 'object' && value !== null) {
    const result: Record<string, unknown> = {};
    for (const [k, v] of Object.entries(value)) {
      result[k] = toJsValue(v);
    }
    return result;
  }
  
  return value;
}


/**
 * Decode the `bindings` payload of a goal-mode `solution` event.
 *
 * `collect_bindings/2` yields a list of `Name-Text` pairs. swipl-wasm encodes
 * that compound as `{ '$t': 't', '-': [[Name, Text]] }`; a dict/array form is
 * also accepted for forward compatibility.
 */
export function decodeSolutionBindings(raw: unknown): DMLBinding[] {
  const normalized = toJsValue(raw);
  if (!Array.isArray(normalized)) {
    return [];
  }

  const bindings: DMLBinding[] = [];
  for (const item of normalized) {
    const decoded = toJsValue(item);
    if (decoded && typeof decoded === 'object') {
      const compound = decoded as Record<string, unknown>;
      const args = compound['-'];
      if (Array.isArray(args) && Array.isArray(args[0]) && args[0].length >= 2) {
        const [name, text] = args[0] as unknown[];
        bindings.push({ name: String(toJsValue(name) ?? ''), value: String(toJsValue(text) ?? '') });
        continue;
      }
      if ('name' in compound || 'value' in compound) {
        bindings.push({
          name: String(toJsValue(compound.name) ?? ''),
          value: String(toJsValue(compound.value) ?? ''),
        });
        continue;
      }
    }
    if (Array.isArray(decoded) && decoded.length >= 2) {
      bindings.push({
        name: String(toJsValue(decoded[0]) ?? ''),
        value: String(toJsValue(decoded[1]) ?? ''),
      });
    }
  }
  return bindings;
}

/** Decode schema field descriptors, including nested `fields` and `itemType`. */
function decodeSchemaFields(rawFields: unknown[]): SchemaField[] {
  return rawFields
    .map((raw) => {
      const field = toJsValue(raw);
      if (!field || typeof field !== 'object') return undefined;
      const f = field as Record<string, unknown>;
      const name = f.name === undefined ? undefined : String(toJsValue(f.name));
      if (!name) return undefined;
      const required = Number(toJsValue(f.required)) === 1;
      const rawDefault = toJsValue(f.default);
      const hasDefault = rawDefault !== undefined && rawDefault !== 'no_default';
      const rawItemType = f.itemType === undefined ? undefined : String(toJsValue(f.itemType));
      const itemType = rawItemType && rawItemType !== 'none' ? rawItemType : undefined;
      const nested = Array.isArray(f.fields) ? decodeSchemaFields(f.fields) : undefined;
      return {
        name,
        type: String(toJsValue(f.type) ?? 'string'),
        required,
        ...(itemType ? { itemType } : {}),
        ...(nested && nested.length > 0 ? { fields: nested } : {}),
        ...(hasDefault ? { default: rawDefault } : {}),
      };
    })
    .filter((field): field is SchemaField => field !== undefined);
}

export function decodeAgentOutputVars(rawOutputVars: unknown): (string | TypedVar)[] {
  const normalized = toJsValue(rawOutputVars);
  if (!Array.isArray(normalized)) {
    return [];
  }

  return normalized.map((value) => {
    if (
      typeof value === 'object'
      && value !== null
      && 'name' in value
      && 'type' in value
      && typeof (value as Record<string, unknown>).name === 'string'
      && typeof (value as Record<string, unknown>).type === 'string'
    ) {
      const record = value as Record<string, unknown>;
      const typed = value as TypedVar;
      if (Array.isArray(record.fields)) {
        typed.fields = decodeSchemaFields(record.fields);
      }
      return typed;
    }
    return String(value);
  });
}

export interface RunnerOptions {
  model: string;
  provider: string;
  temperature: number;
  maxTokens: number;
  baseUrl?: string;
  trace?: boolean;
  streaming?: boolean;
  debug?: boolean;
  // eslint-disable-next-line @typescript-eslint/no-explicit-any
  providerOptions?: Record<string, Record<string, any>>;
  /**
   * Host-provided TypeScript compaction (the REPL path). The callback may return
   * a `memory_compaction` event to surface in the stream.
   */
  compactMessages?: (
    messages: MemoryMessage[],
    lastInputTokens?: number,
    contextWindow?: number,
  ) => Promise<{ messages: MemoryMessage[]; event?: DMLEvent }>;
  reasoningType?: ReasoningType;
  reasoningBudgetMap?: Record<string, number>;
  contextWindow?: number;
  llmBackend?: LLMBackend;
  judgeSelection?: JudgeSelection;
  /** Host image generator for `task(…, media(X))` typed outputs. */
  imageBackend?: ImageBackend;
  /** Resolves `with_model/2` scopes to concrete models. */
  modelResolver?: ModelResolver;
  /** Effective shell backend, passed to nested task agents for their env block. */
  environment?: import('./system/runtime/shell-manager.js').ExecutionEnvironment;
  /** Name of the single capability host tool (default `bash`; the browser uses `python`). */
  capabilityTool?: string;
}

export interface ProcessRequestPayload {
  op: 'agent_self' | 'agent_post' | 'self' | 'spawn' | 'send' | 'receive' | 'requeue' | 'wait' | 'exit' | 'process_info' | 'register' | 'whereis' | 'sleep';
  goal?: string;
  options?: string;
  to?: string;
  message?: string;
  timeout?: number;
  reason?: string;
  pid?: string;
  name?: string;
  ms?: number;
}

/** A process primitive's reply: the result slot key and its raw Prolog term. */
export interface ProcessRequestResult {
  key: 'agent_self' | 'agent_post' | 'self' | 'spawn' | 'send' | 'receive' | 'requeue' | 'wait' | 'exit' | 'process_info' | 'register' | 'whereis' | 'sleep';
  term: string;
}

/** Decode `issue{path, level, message}` dicts from Prolog into `FormIssue[]`. */
function toFormIssues(raw: unknown): FormIssue[] {
  const value = toJsValue(raw);
  if (!Array.isArray(value)) return [];
  return value.map((entry) => {
    const obj = toJsValue(entry) as Record<string, unknown>;
    return {
      path: String(obj?.path ?? ''),
      level: obj?.level === 'warning' ? 'warning' : 'error',
      message: String(obj?.message ?? ''),
    };
  });
}

/**
 * Does this action run the harness's hard rules? `submit` by default; an action
 * may opt out with `validates: []` (or opt in with `all`/`hard`/a path list).
 */
function shouldValidate(spec: FormSpec | undefined, action: string): boolean {
  if (['cancel', 'closed', 'timeout', 'unavailable', 'cancelled', 'invalid'].includes(action)) return false;
  const declared = spec?.actions?.find((entry) => entry.name === action);
  if (!declared) return action === 'submit';
  const validates = declared.validates;
  if (validates === undefined) return action === 'submit';
  if (Array.isArray(validates)) return validates.length > 0;
  return validates === 'all' || validates === 'hard';
}

export interface InternalRunOptions {
  args?: unknown[];
  params?: Record<string, unknown>;
  workspacePath?: string;
  gasLimit?: number;
  tools: Map<string, ToolDefinition>;
  toolPolicy: ToolPolicy | null;
  /** Returns the answer, or undefined to cancel/fail the input request. */
  onInputRequired: (prompt: string) => Promise<string | undefined>;
  /** Handles a DML process primitive (spawn/send/receive/...). */
  onProcessRequest?: (
    request: ProcessRequestPayload,
    signal?: AbortSignal,
  ) => Promise<ProcessRequestResult>;
  signal?: AbortSignal;
  initialMessages?: MemoryMessage[];
  /** Form host state, when the `forms` capability is active (docs/DML_FORMS.md). */
  forms?: FormRegistry;
  /**
   * Called when a form opens, so an interactive host can collect values. Awaited
   * inside the step (like `onInputRequired`), so the run pauses until it returns.
   */
  onForm?: (form: FormEventPayload) => void | Promise<void>;
  /**
   * A turn called `suspend/1`. The host persists the continuation so `--session`
   * can resume it (docs/DML_REPL_SUSPEND_RESUME.md); the run then finishes
   * normally, exactly as `answer/1` does.
   */
  onSuspend?: (payload: SuspendEventPayload) => void | Promise<void>;
  /** Per-run default judgment backend name override. */
  judgeBackend?: string;
  /**
   * Called before each model call. Return false to abort the turn when a
   * budget is exhausted; may be async (e.g. to ask the user to continue).
   */
  onModelCall?: () => boolean | Promise<boolean>;
}

/**
 * What the conversation inbox needs from its host. The top-level run and the tool
 * engine both provide it; the tool engine has no input channel, so it is optional
 * there (`next/1` inside a tool still reads worker messages).
 */
interface ChatSources {
  onInputRequired?: (prompt: string) => Promise<string | undefined>;
  onProcessRequest?: (
    request: ProcessRequestPayload,
    signal?: AbortSignal,
  ) => Promise<ProcessRequestResult>;
  signal?: AbortSignal;
}

interface RunnerExecutionContext {
  workspacePath?: string;
  signal?: AbortSignal;
  toolPolicy?: ToolPolicy | null;
  onModelCall?: () => boolean | Promise<boolean>;
  /** Form host state, so a tool body can call the form primitives. */
  forms?: FormRegistry;
  /** Host interaction for an opened form (called from the tool engine too). */
  onForm?: (form: FormEventPayload) => void | Promise<void>;
  /** Handles a DML process primitive reached inside a tool engine. */
  onProcessRequest?: (
    request: ProcessRequestPayload,
    signal?: AbortSignal,
  ) => Promise<ProcessRequestResult>;
}

interface ParsedJudgment {
  questions: JudgeQuestion[];
  state: JsonValue;
  requiredCapabilities: string[];
  requestedName: string;
  /** with_model/2 scope, or undefined/none for the session model. */
  modelSpec: unknown;
}

/**
 * Tool parameter info extracted from Prolog schema
 */
interface ToolParamInfo {
  name: string;
  type: string;
  /** Human label: the tool head's variable name (`Path`, `Question`). */
  description?: string;
}

/**
 * User tool info from Prolog
 */
/**
 * The error a tool call gets when the tool is already running further up the
 * call chain. Shared by the runtime guard and the withheld-tool stub.
 */
export function unavailableToolError(toolName: string): string {
  return `Tool '${toolName}' is not available in this task: it is already running further up the `
    + 'call chain, and calling it again would recurse. Do not call it again; work with the text '
    + 'you were given, or say what is missing.';
}

/**
 * Parse the `toolScope` a `task/N` carries from `with_tools/2` / `without_tools/2`.
 *
 * Shape: `{$t:'t', whitelist:[[Names]]}` / `blacklist:[[Names]]`, or the atom
 * `none`. The extra list nesting comes from the term's argument list.
 */
export function parseToolScope(raw: unknown): {
  type: 'none' | 'whitelist' | 'blacklist';
  list: string[];
} {
  const value = toJsValue(raw);
  if (!value || typeof value !== 'object' || !('$t' in (value as Record<string, unknown>))) {
    return { type: 'none', list: [] };
  }
  const compound = value as Record<string, unknown>;
  const kind = 'whitelist' in compound ? 'whitelist' : 'blacklist' in compound ? 'blacklist' : null;
  if (!kind) return { type: 'none', list: [] };
  const args = toJsValue(compound[kind]);
  if (!Array.isArray(args) || args.length === 0) return { type: kind, list: [] };
  const inner = toJsValue(args[0]);
  if (!Array.isArray(inner) || inner.length === 0) return { type: kind, list: [] };
  const names = toJsValue(inner[0]);
  return { type: kind, list: Array.isArray(names) ? names.map((n) => String(n)) : [] };
}

interface UserToolInfo {
  name: string;
  description: string;
  inputs: ToolParamInfo[];
  outputs: ToolParamInfo[];
  source: string;
}

/**
 * Map Prolog types to JSON Schema types
 */
function prologTypeToJsonType(prologType: string): string {
  switch (prologType) {
    case 'integer': return 'integer';
    case 'number': return 'number';
    case 'boolean': return 'boolean';
    case 'array': return 'array';
    case 'object': return 'object';
    case 'string':
    default: return 'string';
  }
}

/**
 * A frame in the runner's reentrant execution stack.
 *
 * Frames are strictly depth-first: a parent frame is suspended at an
 * `engine_yield` while a child frame runs to completion, so the per-session
 * result/signal slots (`session_agent_result/2`, `session_pending_signal/2`, …)
 * are never concurrently pending. This is what makes keying those slots by
 * `SessionId` (rather than `FrameId`) safe.
 */
export interface Frame {
  id: string;
  kind: FrameKind;
  depth: number;
}

/**
 * DML execution engine
 * 
 * ARCHITECTURE NOTE: 
 * DML-defined tools now run in ISOLATED Prolog engines, not sharing state
 * with the parent task. This simplifies parallel tool execution (AI SDK
 * may call multiple tools concurrently) and eliminates race conditions.
 */
export class DMLRunner {
  private swipl: SWIPLModule;
  private options: RunnerOptions;
  private sessionId: string = '';
  private currentMemory: MemoryMessage[] = [];
  private stepCounter = 0;
  /**
   * Conversation inbox (docs/DML_CONVERSATION.md §5).
   *
   * A conversation waits on two sources that a harness cannot see at once: the
   * person (the host's input channel) and the session's mailbox (a worker's
   * message). The runner merges them here, so `next/1` is one blocking read and
   * `input/1` is the same read restricted to the person. Items are queued, never
   * dropped: an event that arrives while the person is typing waits its turn.
   */
  private chatInbox: Array<{ kind: 'user' | 'message' | 'closed'; term: string }> = [];
  /** One outstanding host input request at a time, reused across waits. */
  private chatInputPending: Promise<void> | null = null;
  private chatInboxWake: (() => void) | null = null;
  private judgeCache = new Map<string, JudgeAnswer[]>();
  /**
   * DML tools currently executing, innermost last.
   *
   * A tool must not be reachable by any agent it spawns, or `foo(A) :- task(...)`
   * recurses: the agent inside `task/N` calls `foo`, which spawns another agent,
   * and so on. The tool list is built *before* the tool runs (so a static list
   * cannot know), which is why the check is applied when the model calls the
   * tool rather than when the list is built.
   */
  private toolCallStack: string[] = [];
  /**
   * Runner-owned frame table: FrameId -> { frame, engine }.
   * The Prolog session owns the authoritative engine handles
   * (session_frame_engine/2); this map mirrors them for the driver.
   */
  private frames = new Map<string, { frame: Frame; engine: unknown }>();
  /** FrameId of the session's default query frame (created by createEngine). */
  private defaultFrameId: string | null = null;

  constructor(swipl: SWIPLModule, options: RunnerOptions) {
    this.swipl = swipl;
    this.options = options;
  }

  /**
   * Get the current conversation memory
   */
  getMemory(): MemoryMessage[] {
    return [...this.currentMemory];
  }

  /**
   * Run DML code and yield events
   */
  async *run(code: string, options: InternalRunOptions): AsyncGenerator<DMLEvent> {
    // Generate unique session ID
    this.sessionId = `sess_${Date.now()}_${Math.random().toString(36).slice(2)}`;
    const memoryId = `mem_${this.sessionId}`; // Kept for API compatibility
    this.judgeCache.clear();

    try {
      // Mount workspace if path provided
      if (options.workspacePath) {
        try {
          mountWorkspace(this.swipl, options.workspacePath);
        } catch (err) {
          const message = err instanceof Error ? err.message : String(err);
          yield { type: 'error', content: `Failed to mount workspace: ${message}` };
          return;
        }
      }

      // Seed the MI state so top-level DML can inspect initial messages via get_memory/1.
      this.currentMemory = (options.initialMessages ?? []).map((message) => ({
        role: message.role,
        content: message.content,
      }));

    // Build args and params
    const args = this.buildArgs(options);
    const params = this.buildParams(options);

      // Parse the DML code and assert params as facts
      const parseResult = this.parseCode(code, memoryId, params);
      if (parseResult.error) {
        yield { type: 'error', content: parseResult.error };
        return;
      }

      // Create cooperative engine with args (registers the default query frame)
      const engineResult = this.createEngine(memoryId, args, params);
      if (engineResult.error) {
        yield { type: 'error', content: engineResult.error };
        return;
      }

      // Now that the session module exists, install the workspace predicates so
      // an SDK run resolves `read_file/2` and friends exactly like the REPL.
      this.query(`deepclause_mi:repl_inject_workspace_predicates('${this.sessionId}')`);

      const frame = this.defaultFrameId ? this.frames.get(this.defaultFrameId)?.frame : undefined;
      if (!frame) {
        yield { type: 'error', content: 'Failed to register default query frame' };
        return;
      }

      yield* this.stepLoop(frame, options);
    } catch (error) {
      const message = error instanceof Error ? error.message : String(error);
      yield { type: 'error', content: message };
    } finally {
      // Cleanup
      this.cleanup();
    }
  }

  /**
   * Drive a single frame until it finishes or errors, yielding its events.
   *
   * This is the extracted, reentrant form of the original `while(true)` loop.
   * `run()` calls it for the default query frame; `runFrame` calls it for
   * nested frames. Because frames are read from the Prolog frame table via
   * `step_frame/4`, stepping a different frame never disturbs a suspended
   * parent's engine.
   */
  private async *stepLoop(frame: Frame, options: InternalRunOptions): AsyncGenerator<DMLEvent> {
    for await (const event of this.stepLoopInner(frame, options)) {
      // Preserve frame metadata already attached by a nested frame; otherwise
      // stamp this frame so the renderer can attribute output correctly.
      yield {
        ...event,
        frameId: event.frameId ?? frame.id,
        depth: event.depth ?? frame.depth,
        frameKind: event.frameKind ?? frame.kind,
      };
    }
  }

  private async *stepLoopInner(frame: Frame, options: InternalRunOptions): AsyncGenerator<DMLEvent> {
    // Cooperative execution loop
    while (true) {
      // Check for abort
      if (options.signal?.aborted) {
        const reason = options.signal.reason;
        const abortMessage = reason instanceof Error
          ? reason.message
          : typeof reason === 'string' && reason.trim().length > 0
            ? reason
            : 'Execution aborted';
        yield { type: 'error', content: abortMessage };
        break;
      }

      // Step the frame
      const step = this.stepFrame(frame.id);

      // Prolog's own output (warnings from the term reader, `format(user_error,
      // ...)`, a stray `write/1`) is captured by the loader rather than printed,
      // and surfaced here so it renders in order and through the normal path.
      // This is what keeps a warning from scribbling over an interactive frame.
      for (const message of takePrologMessages()) {
        yield message.channel === 'stdout'
          ? { type: 'output', content: message.text, channel: message.channel }
          : { type: 'log', content: message.text, level: message.level, channel: message.channel };
      }

      if (process.env.DEBUG_STEPS) {
        console.log('[MAIN_LOOP] step:', step.status, step.content?.substring(0, 50));
      }

      switch (step.status) {
        case 'output':
          if (step.content) {
            if (process.env.DEBUG_STEPS) {
              console.log('[MAIN_LOOP] yielding output:', step.content.substring(0, 50));
            }
            yield { type: 'output', content: step.content };
          }
          break;

        case 'media': {
          // `output(media(...))` — resolve to a base64 PNG for inline display.
          const payload = (step.payload ?? {}) as Record<string, unknown>;
          const media = {
            path: typeof payload.path === 'string' && payload.path ? payload.path : undefined,
            mimeType: typeof payload.mimeType === 'string' ? payload.mimeType : 'image/png',
            kind: typeof payload.kind === 'string' ? payload.kind : undefined,
            data: typeof payload.data === 'string' && payload.data ? payload.data : undefined,
          };
          const caption = typeof payload.caption === 'string' && payload.caption ? payload.caption : undefined;
          // Images may be inlined as PNG for text UIs; videos and audio are
          // served by path (a host issues a short-lived URL) rather than
          // base64 in every event.
          const resolved = media.mimeType.startsWith('image/')
            ? await resolveMedia(options.workspacePath ?? process.cwd(), media)
            : undefined;
          yield {
            type: 'media',
            media: {
              path: media.path,
              mimeType: media.mimeType,
              kind: media.kind,
              data: resolved?.pngBase64 ?? media.data,
              ...(caption ? { caption } : {}),
            },
          };
          break;
        }

        case 'download': {
          const payload = (step.payload ?? {}) as Record<string, unknown>;
          yield { type: 'download', download: { path: typeof payload.path === 'string' ? payload.path : '' } };
          break;
        }

        case 'html': {
          const payload = (step.payload ?? {}) as Record<string, unknown>;
          yield {
            type: 'html',
            html: { path: typeof payload.path === 'string' ? payload.path : '',
              ...(typeof payload.caption === 'string' && payload.caption ? { caption: payload.caption } : {}) },
          };
          break;
        }

        case 'log':
          if (step.content) {
            yield { type: 'log', content: step.content };
          }
          break;

        case 'answer':
          yield { type: 'answer', content: step.content };
          break;

        case 'suspend': {
          const payload = (step.payload ?? {}) as Record<string, unknown>;
          const continuation = String(toJsValue(payload.continuation) ?? '');
          // The memory arrives as Prolog dicts; serialize it as Prolog text, the
          // form the MI can load back. `String(list)` produced
          // "[object Object],[object Object]", which then failed to load — so a
          // suspended turn used to lose the whole conversation.
          // Bracketed: the record is the *term text* a resume loads back
          // (`repl_set_memory/3`), so it must be a list, not a bare sequence.
          const memory = `[${this.serializeMemoryMessages(this.extractMemoryFromPayload(payload))}]`;
          if (options.onSuspend) await options.onSuspend({ continuation, memory });
          yield { type: 'suspend', suspend: { continuation, memory } };
          break;
        }

        case 'solution': {
          const payload = (step.payload ?? {}) as Record<string, unknown>;
          yield {
            type: 'solution',
            solution: {
              bindings: decodeSolutionBindings(payload.bindings),
              deterministic: String(toJsValue(payload.deterministic) ?? 'false') === 'true',
            },
          };
          break;
        }

        case 'request_agent_loop':
          // Run agent loop for task() predicate. The frame kind decides the
          // tool set: `meta` frames get the host meta tools and hide the
          // harness's own DML tools (proposal §9.2). Budget exhaustion (and any
          // other agent-loop error) is surfaced as an error event.
          try {
            yield* this.handleAgentLoop(
              step.payload,
              '',
              options,
              frame
            );
          } catch (error) {
            yield { type: 'error', content: error instanceof Error ? error.message : String(error) };
            return;
          }
          break;

        case 'meta_result': {
          const payload = (step.payload ?? {}) as Record<string, unknown>;
          yield {
            type: 'meta_result',
            metaResult: {
              code: String(toJsValue(payload.code) ?? ''),
              answer: String(toJsValue(payload.answer) ?? ''),
            },
          };
          break;
        }

        case 'request_exec':
          // Execute external tool
          yield* this.handleExec(
            step.payload,
            options
          );
          break;

        case 'request_proc': {
          // A DML process primitive. The host supplies the result term so the
          // process layer owns all encoding (spec §4).
          const payload = (step.payload ?? {}) as ProcessRequestPayload;
          if (!options.onProcessRequest) {
            this.postProcessResult(String(payload.op), 'error(no_process_host)');
            break;
          }
          try {
            const result = await options.onProcessRequest(payload, options.signal);
            this.postProcessResult(result.key, result.term);
          } catch (error) {
            const message = error instanceof Error ? error.message : String(error);
            this.postProcessResult(String(payload.op), `error(${JSON.stringify(message)})`);
          }
          break;
        }

        case 'request_form': {
          // A form operation. The host owns the registry; the result is posted
          // back so Prolog/MI keeps the encoding (docs/DML_FORMS.md §7).
          const payload = (step.payload ?? {}) as Record<string, unknown>;
          const event = this.handleFormRequest(payload, options.forms);
          if (event) {
            yield event;
            // `update` re-presents too: a rejected submit (or a model editing the
            // form) must reach the person filling it in, with the errors on it.
            if ((event.form?.op === 'open' || event.form?.op === 'update') && options.onForm) {
              await options.onForm(event.form);
            }
          }
          break;
        }

        case 'wait_form': {
          const payload = (step.payload ?? {}) as Record<string, unknown>;
          const formId = String(toJsValue(payload.formId) ?? '');
          const since = Number(toJsValue(payload.since) ?? 0);
          const timeoutMs = Number(toJsValue(payload.timeout) ?? 0);
          this.postFormResult(
            await this.handleFormWait(formId, since, timeoutMs, options.forms, options.signal),
          );
          break;
        }

        case 'wait_next': {
          const accept = String(toJsValue((step.payload as Record<string, unknown>)?.accept) ?? 'any');
          if (this.armChatInput(options)) yield { type: 'input_required', prompt: '' };
          const item = await this.waitForChatItem(accept, options);
          this.postNextResult(item.term);
          break;
        }

        case 'request_sample_token':
          yield* this.handleSampleToken(step.payload, options);
          break;

        case 'request_llm':
          yield* this.handleLlm(step.payload, options);
          break;

        case 'request_judgment':
          yield* this.handleJudgment(step.payload, options);
          break;

        case 'wait_input': {
          // Request user input
          yield { type: 'input_required', prompt: step.prompt };
          const input = await options.onInputRequired(step.prompt ?? '');
          // An aborted frame will never consume an input response. Posting a
          // cancellation here would poison the next foreground frame's input/2.
          if (options.signal?.aborted) break;
          if (input === undefined || input === null) {
            this.cancelInput();
          } else {
            this.provideInput(input);
          }
          break;
        }

        case 'finished':
          // Include trace data if trace mode was enabled
          if (this.options.trace && step.payload) {
            const traceData = toJsValue((step.payload as Record<string, unknown>).trace);
            yield { type: 'finished', trace: Array.isArray(traceData) ? traceData : undefined } as DMLEvent;
          } else {
            yield { type: 'finished' };
          }
          return;

        case 'error':
          if (this.options.trace && step.payload) {
            const traceData = toJsValue((step.payload as Record<string, unknown>).trace);
            yield { type: 'error', content: step.content, trace: Array.isArray(traceData) ? traceData : undefined } as DMLEvent;
          } else {
            yield { type: 'error', content: step.content };
          }
          return;

        default:
          yield { type: 'error', content: `Unknown step status: ${step.status}` };
          return;
      }
    }
  }

  /**
   * Run a specific frame to completion, yielding its events.
   *
   * This is the reentrant entry point used by nested execution (the REPL's
   * `execute` meta tool): the caller builds a child frame with
   * `createNestedFrame`, runs it with this method while the parent frame is
   * suspended, then posts the result back to the parent.
   */
  async *runFrame(frameId: string, options: InternalRunOptions): AsyncGenerator<DMLEvent> {
    const frame = this.frames.get(frameId)?.frame;
    if (!frame) {
      yield { type: 'error', content: `Unknown frame: ${frameId}` };
      return;
    }
    yield* this.stepLoop(frame, options);
  }

  /**
   * Parse DML code into Prolog clauses
   */
  private parseCode(code: string, memoryId: string, params: string): { error?: string } {
    try {
      // Write code to temp file in WASM filesystem
      const tempPath = `/tmp/dml_${Date.now()}.pl`;
      this.swipl.FS.writeFile(tempPath, code);

      // Parse using meta-interpreter, passing params to assert as facts
      const result = this.query(
        `deepclause_mi:parse_dml('${tempPath}', '${this.sessionId}', '${memoryId}', ${params}, Error)`
      );

      if (result && result.Error && result.Error !== 'none') {
        return { error: String(result.Error) };
      }

      return {};
    } catch (error) {
      const message = error instanceof Error ? error.message : String(error);
      return { error: `Parse error: ${message}` };
    }
  }

  /**
   * Build args list for Prolog (positional arguments for agent_main)
   */
  private buildArgs(options: InternalRunOptions): string {
    const args = options.args ?? [];
    const items = args.map(v => this.toPrologTerm(v)).join(', ');
    return `[${items}]`;
  }

  /**
   * Build params dictionary for Prolog (named parameters)
   */
  private buildParams(options: InternalRunOptions): string {
    const params: Record<string, unknown> = {
      workspace_path: options.workspacePath ?? './workspace',
      trace: this.options.trace ?? false,
      ...options.params,
    };

    if (options.gasLimit !== undefined) {
      params['gas_limit'] = options.gasLimit;
    }

    // Convert to Prolog dict syntax (keys must be lowercase atoms)
    const entries = Object.entries(params)
      .map(([k, v]) => `${k.toLowerCase()}: ${this.toPrologTerm(v)}`)
      .join(', ');

    return `params{${entries}}`;
  }

  /**
   * Quote a string as a Prolog atom if it contains non-atom characters.
   * Valid unquoted atoms: start with lowercase letter, contain only [a-zA-Z0-9_]
   */
  private quoteAtom(str: string): string {
    if (/^[a-z][a-zA-Z0-9_]*$/.test(str)) {
      return str;
    }
    // Quote and escape internal single quotes
    return `'${str.replace(/'/g, "''")}'`;
  }

  /**
   * Convert JS value to Prolog term string
   */
  private toPrologTerm(value: unknown): string {
    if (typeof value === 'string') {
      // Escape special characters
      const escaped = value
        .replace(/\\/g, '\\\\')
        .replace(/"/g, '\\"');
      return `"${escaped}"`;
    }
    if (typeof value === 'number') {
      return String(value);
    }
    if (typeof value === 'boolean') {
      return value ? 'true' : 'false';
    }
    if (Array.isArray(value)) {
      const items = value.map(v => this.toPrologTerm(v)).join(', ');
      return `[${items}]`;
    }
    if (value && typeof value === 'object') {
      const entries = Object.entries(value)
        .map(([k, v]) => `${this.quoteAtom(k)}: ${this.toPrologTerm(v)}`)
        .join(', ');
      return `dict{${entries}}`;
    }
    return 'null';
  }

  /**
   * Create cooperative execution engine
   */
  private createEngine(memoryId: string, args: string, params: string): { error?: string; frameId?: string } {
    try {
      const initialMemory = this.serializeMemoryMessages(this.currentMemory);
      // create_engine/6 registers the default `query` frame; default_frame/2
      // returns its FrameId so the runner can address it explicitly.
      const result = this.query(
        `deepclause_mi:create_engine('${this.sessionId}', '${memoryId}', ${args}, ${params}, [${initialMemory}], Engine), deepclause_mi:default_frame('${this.sessionId}', FrameId)`
      );

      if (result && result.Engine && result.FrameId) {
        const frameId = String(toJsValue(result.FrameId));
        const frame: Frame = { id: frameId, kind: 'query', depth: 0 };
        this.frames.set(frameId, { frame, engine: result.Engine });
        this.defaultFrameId = frameId;
        return { frameId };
      }

      return { error: 'Failed to create engine' };
    } catch (error) {
      const message = error instanceof Error ? error.message : String(error);
      return { error: `Engine creation failed: ${message}` };
    }
  }

  /**
   * Create a nested frame that runs a Prolog goal in this session.
   *
   * `goalTerm` is inserted verbatim into create_frame/6, so callers MUST pass
   * a term built with the runner's `toPrologTerm` escaping or parsed from DML
   * via `read_term` — never raw user text (foot gun #18). `stateTerm` is an
   * optional Prolog `state{...}` term; the default is an empty state with no
   * gas limit.
   *
   * Returns the registered frame, or null on failure. The caller is
   * responsible for running (`runFrame`) and ending (`endFrame`) it.
   */
  createNestedFrame(params: {
    kind: FrameKind;
    goalTerm: string;
    depth?: number;
    stateTerm?: string;
  }): Frame | null {
    const depth = params.depth ?? 1;
    const stateTerm = params.stateTerm
      ?? 'state{memory: [], params: params{}, context_stack: [], depth: 0}';
    const result = this.query(
      `deepclause_mi:create_frame('${this.sessionId}', ${params.kind}, ${depth}, ${params.goalTerm}, ${stateTerm}, FrameId)`
    );
    if (!result || !result.FrameId) {
      return null;
    }
    const id = String(toJsValue(result.FrameId));
    const frame: Frame = { id, kind: params.kind, depth };
    this.frames.set(id, { frame, engine: null });
    return frame;
  }

  /** End a frame, destroying its engine in the Prolog session. */
  endFrame(frameId: string): void {
    this.query(`deepclause_mi:end_frame('${frameId}')`);
    this.frames.delete(frameId);
    if (this.defaultFrameId === frameId) {
      this.defaultFrameId = null;
    }
  }

  /**
   * Bind this runner to an existing session id. Used by the REPL's
   * DMLSession, whose session outlives a single `run()`.
   */
  bindSession(sessionId: string): void {
    this.sessionId = sessionId;
  }

  /**
   * Adopt the session's default frame (for example one created by the REPL's
   * `query_start/5`) into the runner's frame table so `runFrame` can drive it.
   */
  registerDefaultFrame(kind: FrameKind, depth = 0): Frame | null {
    const result = this.query(
      `deepclause_mi:default_frame('${this.sessionId}', FrameId)`
    );
    if (!result || !result.FrameId) {
      return null;
    }
    const id = String(toJsValue(result.FrameId));
    const frame: Frame = { id, kind, depth };
    this.frames.set(id, { frame, engine: null });
    this.defaultFrameId = id;
    return frame;
  }

  /**
   * Adopt a Prolog-created frame into the runner's frame table. Used by the
   * REPL for `execute` child frames (`repl_execute_frame/4`).
   */
  registerFrame(frameId: string, kind: FrameKind, depth = 0): Frame {
    const frame: Frame = { id: frameId, kind, depth };
    this.frames.set(frameId, { frame, engine: null });
    return frame;
  }

  /**
   * Drop all runner-side frame bookkeeping without touching Prolog. Used after
   * the REPL clears a session (the Prolog side already ended every frame).
   */
  clearFrames(): void {
    this.frames.clear();
    this.defaultFrameId = null;
  }

  /**
   * Step a specific frame exactly once and return its raw step result.
   * Used by the reentrant driver and nested-execution tests.
   */
  stepFrameOnce(frameId: string): {
    status: string;
    content?: string;
    prompt?: string;
    payload?: unknown;
  } | null {
    if (!this.frames.has(frameId)) {
      return null;
    }
    return this.stepFrame(frameId);
  }

  /**
   * Step the cooperative engine for a frame
   */
  private stepFrame(frameId: string): {
    status: string;
    content?: string;
    prompt?: string;
    payload?: unknown;
  } {
    try {
      const result = this.query(
        `deepclause_mi:step_frame('${frameId}', Status, Content, Payload)`
      );

      // Convert swipl-wasm values to plain JS
      const status = toJsValue(result?.Status);
      const content = toJsValue(result?.Content);
      const payload = toJsValue(result?.Payload);

      return {
        status: String(status ?? 'error'),
        content: typeof content === 'string' ? content : undefined,
        prompt: typeof content === 'string' ? content : undefined,
        payload,
      };
    } catch (error) {
      const message = error instanceof Error ? error.message : String(error);
      return { status: 'error', content: message };
    }
  }

  /**
   * Handle agent loop request (task() predicate)
   */
  private async *handleAgentLoop(
    payload: unknown,
    _memoryId: string, // No longer used - memory comes from payload
    options: InternalRunOptions,
    _frame?: Frame
  ): AsyncGenerator<DMLEvent> {
    const rawPayload = payload as Record<string, unknown>;
    const taskDescription = String(toJsValue(rawPayload.taskDescription) ?? '');
    // `chat` is a conversational turn: tools, no finish, ends when the model
    // stops calling tools (see agent.ts `conversational`).
    const conversational = String(toJsValue(rawPayload.mode) ?? '') === 'chat';
    const stepId = `step_${this.stepCounter++}`;

    yield { type: 'task_activity', taskState: 'started', taskDescription, taskId: stepId };

    let stepSucceeded: boolean | null = null;

    try {
    // The per-model-call budget is enforced inside the agent loop (before each
    // model call) so it also covers multi-iteration turns.

    // Ensure outputVars is an array of either strings or TypedVar objects
    const outputVars = decodeAgentOutputVars(rawPayload.outputVars);
    
    // Parse userTools - now contains schema info as array of tool_info dicts
    const userTools: UserToolInfo[] = [];
    const rawUserTools = toJsValue(rawPayload.userTools);
    if (process.env.DEBUG_RUNNER) {
      console.log('[RUNNER] Raw userTools from Prolog:', JSON.stringify(rawUserTools, null, 2));
    }
    if (Array.isArray(rawUserTools)) {
      for (const tool of rawUserTools) {
        const toolObj = toJsValue(tool) as Record<string, unknown>;
        const toolInfo = this.parseUserToolInfo(toolObj);
        if (toolInfo) {
          userTools.push(toolInfo);
        }
      }
    }

    // Queue for streaming and internal runtime events
    const streamQueue: DMLEvent[] = [];
    let streamResolve: (() => void) | null = null;

    const emitRunnerEvent = (event: DMLEvent) => {
      streamQueue.push(event);
      if (streamResolve) {
        streamResolve();
        streamResolve = null;
      }
    };

    // Extract memory from payload (now passed via state threading)
    const preparedMemory = this.extractMemoryFromPayload(rawPayload);

    // A task with a `media(X)` typed output generates an image instead of running
    // a text agent turn; the harness displays it only when it calls output(media(X)).
    const mediaOutputs = outputVars.filter((v): v is TypedVar => typeof v !== 'string' && v.type === 'media');
    if (mediaOutputs.length > 0) {
      const imageBackend = this.options.imageBackend;
      if (!imageBackend) {
        yield { type: 'error', content: 'image generation is unavailable: no image backend is configured' };
        this.postAgentResult({ success: false, outputs: [], variables: {}, messages: preparedMemory }, preparedMemory);
        stepSucceeded = false;
        return;
      }
      const refs: MediaRef[] = [];
      for (const message of preparedMemory) {
        for (const ref of message.media ?? []) {
          refs.push(ref);
        }
      }
      const generated = await imageBackend.generate({
        prompt: taskDescription,
        refs: refs.length > 0 ? refs : undefined,
        signal: options.signal,
      });
      const variables: Record<string, unknown> = {};
      for (const output of mediaOutputs) {
        variables[output.name] = generated.path;
      }
      this.postAgentResult({ success: true, outputs: [], variables, messages: preparedMemory }, preparedMemory);
      stepSucceeded = true;
      return;
    }

    // Extract reasoning effort and recipe context (from with_reasoning/with_recipe scoping)
    const reasoningEffort = String(toJsValue(rawPayload.reasoningEffort) ?? 'none');
    const recipeContext = String(toJsValue(rawPayload.recipeContext) ?? '');

    // Per-call model override from with_model/2 (undefined = the session model).
    const scopedModel = await this.resolveScope(rawPayload.modelSpec);

    // Build provider options — merge reasoning effort if set
    const baseProviderOptions = this.options.providerOptions ?? {};
    let effectiveProviderOptions = baseProviderOptions;
    const reasoningType = scopedModel?.reasoningType ?? this.options.reasoningType;
    const reasoningBudgetMap = scopedModel?.reasoningBudgetMap ?? this.options.reasoningBudgetMap;
    if (reasoningEffort !== 'none' && reasoningType && reasoningType !== 'none') {
      const reasoningOpts = buildReasoningProviderOptions(
        reasoningEffort,
        reasoningType,
        reasoningBudgetMap,
      );
      effectiveProviderOptions = { ...baseProviderOptions, ...reasoningOpts } as typeof baseProviderOptions;
    }

    // Prepend recipe context as a system message if present
    let effectiveMemory = preparedMemory;
    if (recipeContext) {
      effectiveMemory = [
        { role: 'system', content: `Recipe guidance:\n\n${recipeContext}` },
        ...preparedMemory,
      ];
    }

    // Store current memory for getMemory() access
    this.currentMemory = effectiveMemory;

    const emitToolEvent = (event: DMLEvent) => {
      emitRunnerEvent(event);
    };

    // Callback for tool output events
    const onToolOutput = (text: string) => {
      emitToolEvent({ type: 'output', content: text });
    };

    // Augment registered tools with internal ask_user so DML tools can call exec(ask_user(...))
    const augmentedTools = new Map(options.tools);
    if (!augmentedTools.has('ask_user')) {
      augmentedTools.set('ask_user', {
        description: 'Ask the user for input or clarification',
        parameters: {
          type: 'object',
          properties: {
            prompt: { type: 'string', description: 'The question or prompt to show the user' }
          },
          required: ['prompt']
        },
        execute: async (args) => {
          const argsObj = args as Record<string, unknown>;
          const prompt = (argsObj.prompt ?? argsObj.arg1 ?? Object.values(argsObj).find(v => typeof v === 'string')) as string;
          if (!prompt) {
            return { error: 'No prompt provided to ask_user' };
          }
          try {
            emitToolEvent({ type: 'input_required', prompt });
            const response = await options.onInputRequired(prompt);
            if (response === undefined || response === null) {
              return { cancelled: true };
            }
            return { user_response: response };
          } catch (err) {
            return { error: String(err) };
          }
        },
      });
    }

    // Callback to emit tool call events
    const emitToolCall = (toolName: string, args: Record<string, unknown>) => {
      emitToolEvent({ type: 'tool_call', toolName, toolArgs: args });
    };

    // Build available tools for the agent: the harness's DML tool/2 predicates
    // plus registered TS tools (reachable via exec/2).
    const selfReportingTools = undefined;
    // Tools already executing further up the call chain are NOT offered to this
    // agent. This is the `task/N` inside a tool: the tool that spawned this agent
    // is on the stack, and offering it would invite the model to call the thing
    // that is already running. A withheld tool is still declared (with the reason
    // in its description) so a stray call gets an explanation, but it cannot run.
    const withheld = [...this.toolCallStack];
    // `with_tools/2` / `without_tools/2` on this `task/N` narrow the list further.
    // This path used to ignore the scope, so scoping a `task/N` inside a predicate
    // silently did nothing.
    const scope = parseToolScope(rawPayload.toolScope);
    const scopedUserTools = scope.type === 'whitelist'
      ? userTools.filter((t) => scope.list.includes(t.name))
      : scope.type === 'blacklist'
        ? userTools.filter((t) => !scope.list.includes(t.name))
        : userTools;
    const availableTools = this.buildAgentTools(
      scopedUserTools,
      options.toolPolicy,
      async (toolName: string, args: Record<string, unknown>) => {
        if (this.toolCallStack.includes(toolName)) {
          return { result: { error: unavailableToolError(toolName) }, outputs: [] };
        }
        return this.executeToolIsolated(
          toolName,
          args,
          augmentedTools,
          onToolOutput,
          {
            workspacePath: options.workspacePath,
            signal: options.signal,
            toolPolicy: options.toolPolicy,
            onModelCall: options.onModelCall,
            onProcessRequest: options.onProcessRequest,
            forms: options.forms,
            onForm: options.onForm,
          },
          withheld,
          emitToolCall,
          emitToolEvent,
        );
      },
      withheld,
    );

    // Run agent loop with streaming support
    const resultPromise = runAgentLoop({
      taskDescription,
      outputVars,
      conversational,
      // A chat turn does not end while a form it opened is still unanswered: the
      // model may have rendered the form and then replied without waiting (it
      // does not have to know the two-call protocol). Wait for the submission and
      // hand it back as the next turn's input, so nothing is lost.
      onIdleTurn: async () => {
        if (!conversational || !options.forms) return null;
        const awaiting = options.forms.awaitingForms();
        if (awaiting.length === 0) return null;
        const waits = await Promise.all(
          awaiting.map((record) => options.forms!.wait(record.formId, -1, { signal: options.signal })),
        );
        return waits
          .map((change) => {
            const values = JSON.stringify(change.values ?? {});
            return change.action === 'submit'
              ? `The person submitted the form ${change.formId}: ${values}`
              : `The person dismissed the form ${change.formId} (action: ${change.action}).`;
          })
          .join('\n');
      },
      memory: effectiveMemory,
      tools: availableTools,
      workspacePath: options.workspacePath,
      environment: this.options.environment,
      capabilityTool: this.options.capabilityTool,
      resolveMedia: (refs) => this.readMediaRefs(options.workspacePath, refs),
      modelOptions: {
        model: scopedModel?.id ?? this.options.model,
        provider: scopedModel?.provider ?? this.options.provider,
        temperature: scopedModel?.temperature ?? this.options.temperature,
        maxOutputTokens: scopedModel?.maxTokens ?? this.options.maxTokens,
        baseUrl: this.options.baseUrl,
        providerOptions: effectiveProviderOptions,
        target: scopedModel,
        ...(reasoningEffort === 'none' ? {} : { reasoning: reasoningEffort }),
      },
      streaming: this.options.streaming,
      debug: this.options.debug,
      onOutput: (_text) => { /* Final outputs handled after completion */ },
      onStream: (chunk: string, done: boolean) => {
        streamQueue.push({ type: 'stream', content: chunk, done });
        if (streamResolve) {
          streamResolve();
          streamResolve = null;
        }
      },
      onReasoning: (chunk: string, done: boolean) => {
        streamQueue.push({ type: 'reasoning', content: chunk, done });
        if (streamResolve) {
          streamResolve();
          streamResolve = null;
        }
      },
      onToolCall: (toolName: string, args: Record<string, unknown>) => {
        streamQueue.push({ type: 'tool_call', toolName, toolArgs: args });
        if (streamResolve) {
          streamResolve();
          streamResolve = null;
        }
      },
      onUsage: (usage) => {
        streamQueue.push({ type: 'usage', usage });
        if (streamResolve) {
          streamResolve();
          streamResolve = null;
        }
      },
      onModelCallPhase: (phase) => {
        streamQueue.push({ type: 'model_call', modelCallState: phase, modelId: this.options.model });
        if (streamResolve) {
          streamResolve();
          streamResolve = null;
        }
      },
      selfReportingTools,
      onToolResult: (toolName, toolArgs, toolResult) => {
        streamQueue.push(buildToolCompletionEvent(toolName, toolArgs, toolResult));
        if (streamResolve) {
          streamResolve();
          streamResolve = null;
        }
      },
      onBeforeModelCall: async (messages, lastInputTokens) => {
        const hostCompacted = await this.applyHostCompaction(
          messages,
          lastInputTokens,
          emitRunnerEvent,
          scopedModel?.contextWindow,
        );
        return hostCompacted ?? messages;
      },
      onAskUser: options.onInputRequired,
      onModelCall: options.onModelCall,
      signal: options.signal,
      llmBackend: this.options.llmBackend,
    });

    // Drain host events as they arrive. This must run even when not streaming:
    // a tool can block on a host request — a form wait, an `ask_user` — and that
    // request must reach the consumer *before* the tool returns, or the run
    // deadlocks. Non-streaming queues no stream/reasoning chunks, so yielding
    // everything here is equivalent.
    {
      while (true) {
        // Process any queued events
        while (streamQueue.length > 0) {
          yield streamQueue.shift()!;
        }

        // Check if result is ready
        const raceResult = await Promise.race([
          resultPromise.then(
            r => ({ type: 'done' as const, result: r }),
            (error: unknown) => ({ type: 'failed' as const, error }),
          ),
          new Promise<{ type: 'stream' }>(resolve => {
            streamResolve = () => resolve({ type: 'stream' });
          }),
        ]);

        if (raceResult.type === 'failed') {
          const message = raceResult.error instanceof Error
            ? raceResult.error.message
            : String(raceResult.error);
          if (!conversational) throw raceResult.error;
          // A conversation must survive a failed turn: report it and keep the
          // memory as it was, so the person can simply type again. Failing the
          // turn here would end `loop :- input(A), chat(A), loop.`
          this.postAgentResult(
            { success: false, outputs: [], variables: {}, messages: [] },
            preparedMemory.filter((entry) => entry.role === 'system'),
            message,
          );
          return;
        }

        if (raceResult.type === 'done') {
          // Drain remaining queue
          while (streamQueue.length > 0) {
            yield streamQueue.shift()!;
          }

          // In streaming mode, output was already shown via onStream - don't
          // repeat it. The outputs array is kept for memory/history purposes.
          if (!this.options.streaming) {
            for (const output of raceResult.result.outputs) {
              yield { type: 'output', content: output };
            }
          }

          const finalizedMemory = [
            ...preparedMemory.filter((message) => message.role === 'system'),
            ...raceResult.result.messages,
          ];

          while (streamQueue.length > 0) {
            yield streamQueue.shift()!;
          }

          // Update memory with full agent conversation
          this.currentMemory = finalizedMemory;

          // Post result back to Prolog
          stepSucceeded = raceResult.result.success;
          this.postAgentResult(raceResult.result, finalizedMemory);
          return;
        }
        // Otherwise continue loop to yield queued stream events
      }
    }
    } finally {
      yield {
        type: 'task_activity',
        taskState: stepSucceeded === true ? 'completed' : 'failed',
        taskId: stepId,
      };
    }
  }

  /**
   * Handle one-token sampling request (sample_token/2-3)
   */
  private async *handleSampleToken(
    payload: unknown,
    options: InternalRunOptions,
  ): AsyncGenerator<DMLEvent> {
    const data = payload as Record<string, unknown>;
    const prompt = String(toJsValue(data.prompt) ?? '');
    const rawAllowedTokens = toJsValue(data.allowedTokens);
    const allowedTokens = Array.isArray(rawAllowedTokens)
      ? rawAllowedTokens.map((token) => String(token))
      : [];
    const stepId = `step_${this.stepCounter++}`;
    const taskDescription = prompt || 'sample_token';

    yield { type: 'task_activity', taskState: 'started', taskDescription, taskId: stepId };

    let succeeded = false;
    try {
      const scopedModel = await this.resolveScope(data.modelSpec);
      const { token, usage } = await sampleSingleToken({
        prompt,
        allowedTokens,
        modelOptions: {
          provider: scopedModel?.provider ?? this.options.provider,
          model: scopedModel?.id ?? this.options.model,
          temperature: scopedModel?.temperature ?? this.options.temperature,
          baseUrl: this.options.baseUrl,
          providerOptions: this.options.providerOptions,
          target: scopedModel,
        },
        signal: options.signal,
        llmBackend: this.options.llmBackend,
      });
      succeeded = true;
      this.postSampleTokenResult({ success: true, token });
      if (usage) {
        yield { type: 'usage', usage } as DMLEvent;
      }
    } catch (error) {
      const message = error instanceof Error ? error.message : String(error);
      this.postSampleTokenResult({ success: false, error: message });
      yield { type: 'log', content: `sample_token failed: ${message}` };
    } finally {
      yield { type: 'task_activity', taskState: succeeded ? 'completed' : 'failed', taskId: stepId };
    }
  }

  /**
   * Handle direct one-shot LLM request (llm/2)
   */
  private async *handleLlm(
    payload: unknown,
    options: InternalRunOptions,
  ): AsyncGenerator<DMLEvent> {
    const data = payload as Record<string, unknown>;
    const messages = this.extractMessagesFromValue(data.messages);
    const stepId = `step_${this.stepCounter++}`;
    const taskDescription = summarizeLlmMessages(messages);

    yield { type: 'task_activity', taskState: 'started', taskDescription, taskId: stepId };

    let succeeded = false;
    try {
      const scopedModel = await this.resolveScope(data.modelSpec);
      const { text, usage } = await generateLlmReply({
        messages,
        modelOptions: {
          provider: scopedModel?.provider ?? this.options.provider,
          model: scopedModel?.id ?? this.options.model,
          temperature: scopedModel?.temperature ?? this.options.temperature,
          maxOutputTokens: scopedModel?.maxTokens ?? this.options.maxTokens,
          baseUrl: this.options.baseUrl,
          providerOptions: this.options.providerOptions,
          target: scopedModel,
        },
        signal: options.signal,
        llmBackend: this.options.llmBackend,
        resolveMedia: (refs) => this.readMediaRefs(options.workspacePath, refs),
      });
      succeeded = true;
      this.postLlmResult({ success: true, text });
      if (usage) {
        yield { type: 'usage', usage } as DMLEvent;
      }
    } catch (error) {
      const message = error instanceof Error ? error.message : String(error);
      this.postLlmResult({ success: false, error: message });
      yield { type: 'log', content: `llm/2 failed: ${message}` };
    } finally {
      yield { type: 'task_activity', taskState: succeeded ? 'completed' : 'failed', taskId: stepId };
    }
  }

  /**
   * Handle a semantic judgment request (judge/2 and the one-off predicates).
   */
  private async *handleJudgment(
    payload: unknown,
    options: InternalRunOptions,
  ): AsyncGenerator<DMLEvent> {
    const parsed = this.parseJudgmentPayload(payload);
    const ids = parsed.questions.map((question) => question.id);
    const backendName =
      parsed.requestedName === 'default'
        ? options.judgeBackend ?? this.options.judgeSelection?.defaultName ?? 'llm'
        : parsed.requestedName;
    const stepId = `judge_${this.stepCounter++}`;

    yield {
      type: 'task_activity',
      taskState: 'started',
      taskDescription: `judge[${backendName}]: ${ids.join(', ')}`,
      taskId: stepId,
      judgeBackend: backendName,
      judgeQuestionIds: ids,
      judgeState: 'started',
    };

    const result = await this.completeJudgment(parsed, { signal: options.signal, judgeBackend: options.judgeBackend });
    if (result.error) {
      this.postJudgmentResult({ success: false, error: result.error });
      yield { type: 'log', content: `judgment failed: ${result.error}` };
    } else {
      this.postJudgmentResult({ success: true, values: result.values ?? [] });
      if (result.usage) {
        yield {
          type: 'usage',
          usage: {
            inputTokens: result.usage.inputTokens,
            outputTokens: result.usage.outputTokens,
            totalTokens:
              result.usage.totalTokens ?? result.usage.inputTokens + result.usage.outputTokens,
          },
          usageSource: 'judge',
          usageModel: result.usageModel,
        };
      }
    }

    yield {
      type: 'task_activity',
      taskState: result.error ? 'failed' : 'completed',
      taskId: stepId,
      judgeBackend: result.backendName,
      judgeQuestionIds: result.ids,
      judgeState: result.error ? 'failed' : 'completed',
    };
  }

  private parseJudgmentPayload(payload: unknown): ParsedJudgment {
    const data = (payload ?? {}) as Record<string, unknown>;
    return {
      questions: parseJudgeQuestions(data.questions),
      state: normalizeJudgeState(data.state),
      requiredCapabilities: Array.isArray(data.requires) ? data.requires.map(String) : [],
      requestedName: typeof data.backend === 'string' ? data.backend : 'default',
      modelSpec: data.modelSpec,
    };
  }

  private async completeJudgment(
    parsed: ParsedJudgment,
    context: { signal?: AbortSignal; judgeBackend?: string },
  ): Promise<{
    backendName: string;
    ids: string[];
    values?: Array<string | number>;
    usage?: JudgeUsage;
    usageModel?: string;
    error?: string;
  }> {
    const selection = this.options.judgeSelection;
    const defaultName = context.judgeBackend ?? selection?.defaultName ?? 'llm';
    const backendName = parsed.requestedName === 'default' ? defaultName : parsed.requestedName;
    const ids = parsed.questions.map((question) => question.id);
    try {
      const backend = selection?.backends.get(backendName);
      if (!backend) throw new Error(`Unknown judgment backend: ${backendName}`);
      const missing = parsed.requiredCapabilities.filter(
        (capability) => !(backend.capabilities as unknown as Record<string, unknown>)[capability],
      );
      if (missing.length > 0) {
        throw new Error(`Judgment backend '${backendName}' lacks required capabilities: ${missing.join(', ')}`);
      }

      // with_model/2 scopes LLM-backed judges. A backend with its own fixed
      // model (Jev, mock, a custom service) stays authoritative: the scope is
      // ignored rather than silently replacing its model.
      const target = backend.supportsModelOverride
        ? await this.resolveScope(parsed.modelSpec)
        : undefined;
      const model = target?.id ?? this.options.model;
      const cacheModel = target ? `${target.provider}:${target.id}` : model;
      const key = judgeCacheKey(backend.id, cacheModel, parsed.state, parsed.questions);
      const cached = this.judgeCache.get(key);
      if (cached) {
        return { backendName, ids, values: judgeAnswersToValues(parsed.questions, cached) };
      }

      const response = await backend.complete({
        state: parsed.state,
        questions: parsed.questions,
        signal: context.signal,
        model,
        target,
        requiredCapabilities: parsed.requiredCapabilities as Array<keyof JudgeCapabilities>,
      });
      const answers = validateJudgeAnswers(parsed.questions, response.answers);
      this.judgeCache.set(key, answers);
      return {
        backendName,
        ids,
        values: judgeAnswersToValues(parsed.questions, answers),
        usage: response.usage,
        usageModel: response.model ?? cacheModel,
      };
    } catch (error) {
      return {
        backendName,
        ids,
        error: error instanceof Error ? error.message : String(error),
      };
    }
  }

  private postJudgmentResult(result: {
    success: boolean;
    values?: Array<string | number>;
    error?: string;
  }): void {
    if (result.success) {
      this.query(
        `deepclause_mi:post_judgment_result('${this.sessionId}', success, ${valuesToPrologList(result.values ?? [])})`,
      );
    } else {
      this.query(
        `deepclause_mi:post_judgment_result('${this.sessionId}', failure, ${this.toPrologTerm(result.error ?? 'Unknown error')})`,
      );
    }
  }

  /**
   * Handle exec request (exec() predicate)
   */
  private async *handleExec(
    payload: unknown,
    options: InternalRunOptions
  ): AsyncGenerator<DMLEvent> {
    const { toolName, args } = payload as {
      toolName: string;
      args: unknown[];
    };

    // Check tool policy (ask_user is the human channel and is exempt).
    const policyCheck = checkToolPolicy(toolName, options.toolPolicy);
    if (!policyCheck.allowed) {
      yield { type: 'log', content: `Tool '${toolName}' blocked by policy: ${policyCheck.reason}` };
      this.postExecResult({ success: false, error: policyCheck.reason });
      return;
    }

    // Get tool definition. `ask_user` is SDK-internal so exec(ask_user(...))
    // works in DML even when no capability tools are registered.
    const tool = toolName === 'ask_user'
      ? this.internalAskUserTool(options)
      : options.tools.get(toolName);
    if (!tool) {
      // Emit start+failure so the renderer shows the reason. A lone `log` event
      // is not rendered in goal mode, so an unknown tool used to fail with no
      // explanation at all — just `false.`
      yield buildToolStartEvent(toolName, {});
      yield buildToolFailureEvent(toolName, {}, new Error(`Tool not found: ${toolName}`));
      this.postExecResult({ success: false, error: `Tool not found: ${toolName}` });
      return;
    }

    let argsObj: Record<string, unknown> | null = null;

    try {
      // Execute tool
      argsObj = this.argsToObject(args, tool);

      // A call that names a parameter the tool does not have cannot mean what it
      // says, and dropping the key silently is how `stdin` looked like it worked.
      const validation = validateToolArguments(toolName, tool.parameters, argsObj);
      if (!validation.ok) {
        yield buildToolStartEvent(toolName, argsObj);
        yield buildToolFailureEvent(toolName, argsObj, new Error(validation.error));
        this.postExecResult({ success: false, error: validation.error });
        return;
      }

      // Emit tool_call event before execution
      yield buildToolStartEvent(toolName, argsObj);
      
      const result = await tool.execute(argsObj, { signal: options.signal });

      yield buildToolCompletionEvent(toolName, argsObj, result);

      // Post result back to Prolog
      this.postExecResult({ success: true, result });
    } catch (error) {
      const message = error instanceof Error ? error.message : String(error);
      if (argsObj) {
        yield buildToolFailureEvent(toolName, argsObj, error);
      }
      yield { type: 'log', content: `Tool '${toolName}' error: ${message}` };
      this.postExecResult({ success: false, error: message });
    }
  }

  /**
   * Convert positional args to object based on tool schema
   */
  private argsToObject(args: unknown[], tool: ToolDefinition): Record<string, unknown> {
    if (process.env.DEBUG_RUNNER) {
      console.log('[RUNNER] argsToObject input:', JSON.stringify(args));
    }
    
    // Helper to unwrap Prolog values (PrologString, etc.)
    const unwrap = (val: unknown): unknown => {
      if (val && typeof val === 'object') {
        const obj = val as Record<string, unknown>;
        // PrologString: { '$t': 's', v: 'actual value' }
        if (obj['$t'] === 's' && 'v' in obj) {
          return obj['v'];
        }
        // Recursively unwrap
        return toJsValue(val);
      }
      return val;
    };

    // Helper to check if object looks like a dict (has regular keys, not just Prolog markers)
    const isDictLike = (obj: Record<string, unknown>): boolean => {
      const keys = Object.keys(obj);
      // Skip if it's a Prolog tagged value
      if ('$t' in obj || '$tag' in obj) return false;
      // Has at least one regular key
      return keys.some(k => !k.startsWith('$'));
    };
    
    // Helper to extract named args from Prolog key:value terms
    // Format: { '$t': 't', ':': [['key', value]] } or similar
    const extractNamedArgs = (args: unknown[]): Record<string, unknown> | null => {
      const result: Record<string, unknown> = {};
      let foundNamed = false;
      
      for (const arg of args) {
        if (arg && typeof arg === 'object') {
          const obj = arg as Record<string, unknown>;
          // Handle { '$t': 't', ':': [['name', value]] }
          if (obj['$t'] === 't' && ':' in obj) {
            const colonData = obj[':'] as unknown[];
            if (Array.isArray(colonData) && colonData.length > 0) {
              const [name, value] = colonData[0] as [string, unknown];
              result[name] = unwrap(value);
              foundNamed = true;
            }
          }
          // Handle { '$tag': ':', ... } format
          else if (obj['$tag'] === ':') {
            const name = String(obj[1] ?? '');
            const value = obj[2];
            if (name) {
              result[name] = unwrap(value);
              foundNamed = true;
            }
          }
        }
      }
      
      return foundNamed ? result : null;
    };
    
    // First, try to extract named args (query:Value format)
    const namedArgs = extractNamedArgs(args);
    if (namedArgs) {
      if (process.env.DEBUG_RUNNER) {
        console.log('[RUNNER] Extracted named args:', JSON.stringify(namedArgs));
      }
      return namedArgs;
    }

    // If args is a single dict-like object, unwrap and return it
    if (args.length === 1 && typeof args[0] === 'object' && args[0] !== null) {
      const obj = args[0] as Record<string, unknown>;
      if (isDictLike(obj)) {
        // It's already a dict, unwrap values and return
        const result: Record<string, unknown> = {};
        for (const [k, v] of Object.entries(obj)) {
          if (!k.startsWith('$')) {
            result[k] = unwrap(v);
          }
        }
        return result;
      }
      // Fall through to positional mapping
    }

    // Map positional args to schema properties
    // Handle both JSON Schema (with properties) and Zod schema (with shape)
    let keys: string[] = [];
    const params = tool.parameters as unknown as Record<string, unknown>;
    
    // Check for JSON Schema properties
    if (params.properties && typeof params.properties === 'object') {
      keys = Object.keys(params.properties as Record<string, unknown>);
    }
    // Check for Zod schema shape
    else if (params._def && typeof params._def === 'object') {
      const def = params._def as { shape?: () => Record<string, unknown> };
      if (typeof def.shape === 'function') {
        keys = Object.keys(def.shape());
      }
    }
    // Try zodToJsonSchema shape property directly
    else if (params.shape && typeof params.shape === 'object') {
      keys = Object.keys(params.shape as Record<string, unknown>);
    }

    if (process.env.DEBUG_RUNNER) {
      console.log('[RUNNER] Tool parameter keys:', keys);
    }
    
    if (keys.length > 0) {
      const result: Record<string, unknown> = {};
      keys.forEach((key, i) => {
        if (i < args.length) {
          result[key] = unwrap(args[i]);
        }
      });
      return result;
    }

    // Fallback: first arg as input
    return { input: unwrap(args[0]) };
  }

  /**
   * Parse user tool info from Prolog dict
   */
  private parseUserToolInfo(toolObj: Record<string, unknown>): UserToolInfo | null {
    const name = String(toJsValue(toolObj.name) ?? '');
    if (!name) return null;

    const schema = toJsValue(toolObj.schema) as Record<string, unknown> | null;
    const source = String(toJsValue(toolObj.source) ?? '');
    
    let description = '';
    const inputs: ToolParamInfo[] = [];
    const outputs: ToolParamInfo[] = [];

    if (schema) {
      description = String(toJsValue(schema.description) ?? '');
      
      const rawInputs = toJsValue(schema.inputs);
      if (Array.isArray(rawInputs)) {
        for (const input of rawInputs) {
          const inputObj = toJsValue(input) as Record<string, unknown>;
          inputs.push({
            name: String(toJsValue(inputObj.name) ?? ''),
            type: String(toJsValue(inputObj.type) ?? 'string'),
            description: typeof toJsValue(inputObj.description) === 'string'
              ? String(toJsValue(inputObj.description))
              : undefined,
          });
        }
      }

      const rawOutputs = toJsValue(schema.outputs);
      if (Array.isArray(rawOutputs)) {
        for (const output of rawOutputs) {
          const outputObj = toJsValue(output) as Record<string, unknown>;
          outputs.push({
            name: String(toJsValue(outputObj.name) ?? ''),
            type: String(toJsValue(outputObj.type) ?? 'string'),
            description: typeof toJsValue(outputObj.description) === 'string'
              ? String(toJsValue(outputObj.description))
              : undefined,
          });
        }
      }
    }

    return { name, description, inputs, outputs, source };
  }

  /**
   * Build tools available to agent loop
   * Only includes tools defined in DML - registered TypeScript tools are NOT exposed to the LLM.
   * DML tools can internally call exec/2 to use registered tools.
   */
  private buildAgentTools(
    userTools: UserToolInfo[],
    _policy: ToolPolicy | null,
    executeToolInline: (toolName: string, args: Record<string, unknown>) => Promise<{ result: unknown; outputs: string[] }>,
    excludedTools: string[] = []
  ): Map<string, ToolDefinition> {
    const result = new Map<string, ToolDefinition>();
    if (process.env.DC_TRACE_TOOLS) {
      // Append to a file: inside the TUI, stderr is not visible.
      try {
        const { appendFileSync } = require('fs') as typeof import('fs');
        appendFileSync(
          process.env.DC_TRACE_TOOLS,
          `executing=${JSON.stringify(this.toolCallStack)} withheld=${JSON.stringify(excludedTools)} offered=${JSON.stringify(userTools.map((t) => t.name))}\n`,
        );
      } catch { /* diagnostics must not break a run */ }
    }

    // Add user-defined tools from DML file with schema info
    // These are the ONLY tools the LLM can call during task()
    // Do not apply the host runtime-tool policy to these DML predicates. Their
    // nested exec/2 calls pass through handleExec/executeToolIsolated, where
    // the policy still restricts actual host capabilities.
    for (const tool of userTools) {
      // A withheld tool keeps its place in the list (so a call gets the reason),
      // but carries no schema and a refusing implementation.
      if (excludedTools.includes(tool.name)) continue;
      // Build JSON Schema properties from inputs. The wire name stays `argN`,
      // and the head's variable name (`Path`, `Question`) is the description, so
      // the model knows what an argument means.
      const properties: Record<string, { type: string; description?: string }> = {};
      const required: string[] = [];

      for (const input of tool.inputs) {
        properties[input.name] = {
          type: prologTypeToJsonType(input.type),
          description: input.description ?? `Input (${input.type})`,
        };
        required.push(input.name);
      }

      // Build description (without Prolog source - keep prompts clean). Name the
      // output too: the last argument is the result, not another input.
      const output = tool.outputs?.[0];
      const description = [
        tool.description || `Tool: ${tool.name}`,
        output ? `Returns ${output.description ?? output.name}.` : '',
      ].filter(Boolean).join(' ');

      // Capture tool name for closure
      const toolName = tool.name;
      
      result.set(tool.name, {
        description,
        parameters: { 
          type: 'object', 
          properties,
          required: required.length > 0 ? required : undefined,
        },
        execute: async (args) => {
          if (process.env.DC_TRACE_TOOLS) {
            // eslint-disable-next-line no-console
            console.error('[toolCall] %s executing=[%s] -> %s', toolName, this.toolCallStack.join(','), this.toolCallStack.includes(toolName) ? 'REFUSED' : 'ran');
          }
          // The list is built before the tool runs, so a tool already on the call
          // stack is refused here rather than being withheld from the list.
          if (this.toolCallStack.includes(toolName)) {
            return { error: unavailableToolError(toolName) };
          }
          // Execute tool inline via main Prolog engine (shares state with task)
          const { result: toolResult } = await executeToolInline(toolName, args);
          return toolResult;
        },
      });
    }

    // Withheld tools are still declared, but their implementation refuses with
    // the reason. Dropping them entirely makes a call look like a missing tool,
    // which reads as a broken harness and invites a retry loop.
    for (const tool of userTools) {
      if (!excludedTools.includes(tool.name)) continue;
      result.set(tool.name, {
        description: `${tool.description || `Tool: ${tool.name}`} (unavailable in this task)`,
        parameters: { type: 'object', properties: {} },
        execute: async () => ({ error: unavailableToolError(tool.name) }),
      });
    }

    // NOTE: Registered TypeScript tools are NOT added here.
    // They are only available via exec/2 in DML code.
    // DML tools can call exec/2 internally to use registered tools.

    return result;
  }

  /**
   * Execute a DML-defined tool in isolation using its own engine
   * 
   * SIMPLIFIED: Tools now run in their own isolated Prolog engine, not sharing
   * state with the parent task. This eliminates:
   * - Race conditions from parallel tool calls
   * - Complex signal-based coordination
   * - Mutex requirements
   * 
   * The tool can still call exec() for external tools (TypeScript registered tools).
   * We step the tool engine and handle request_exec signals.
   * 
   * @param excludedTools - Tools currently on the call stack (for recursion prevention)
   * @param onToolCall - Callback to emit tool call events from nested tasks
   */
  private async executeToolIsolated(
    toolName: string,
    args: Record<string, unknown>,
    registeredTools: Map<string, ToolDefinition>,
    onOutput: (text: string) => void,
    runContext: RunnerExecutionContext,
    excludedTools: string[] = [],
    onToolCall?: (toolName: string, args: Record<string, unknown>) => void,
    onToolEvent?: (event: DMLEvent) => void,
  ): Promise<{ result: unknown; outputs: string[] }> {
    if (this.toolCallStack.includes(toolName)) {
      return { result: { error: unavailableToolError(toolName) }, outputs: [] };
    }
    this.toolCallStack.push(toolName);
    try {
      return await this.executeToolIsolatedInner(
        toolName, args, registeredTools, onOutput, runContext, excludedTools, onToolCall, onToolEvent,
      );
    } finally {
      const index = this.toolCallStack.lastIndexOf(toolName);
      if (index !== -1) this.toolCallStack.splice(index, 1);
    }
  }

  private async executeToolIsolatedInner(
    toolName: string,
    args: Record<string, unknown>,
    registeredTools: Map<string, ToolDefinition>,
    onOutput: (text: string) => void,
    runContext: RunnerExecutionContext,
    excludedTools: string[] = [],
    onToolCall?: (toolName: string, args: Record<string, unknown>) => void,
    onToolEvent?: (event: DMLEvent) => void,
  ): Promise<{ result: unknown; outputs: string[] }> {
    const outputs: string[] = [];
    
    if (process.env.DEBUG_RUNNER) {
      console.log('[RUNNER] executeToolIsolated called for:', toolName);
    }
    
    // Convert args to Prolog list format (sorted by key name for consistent ordering)
    const sortedArgs = Object.entries(args)
      .sort(([a], [b]) => a.localeCompare(b))
      .map(([, v]) => this.toPrologTerm(v));
    const argsListStr = `[${sortedArgs.join(', ')}]`;
    
    // Create tool engine
    const createGoal = `deepclause_mi:create_tool_engine('${this.sessionId}', "${toolName}", ${argsListStr}, ToolEngineId)`;
    
    if (process.env.DEBUG_RUNNER) {
      console.log('[RUNNER] Creating tool engine:', createGoal);
    }
    
    const createResult = this.query(createGoal);
    if (createResult === null) {
      return { result: { error: `Failed to create tool engine for ${toolName}` }, outputs };
    }
    
    const toolEngineId = String(toJsValue(createResult.ToolEngineId));
    
    if (process.env.DEBUG_RUNNER) {
      console.log('[RUNNER] Tool engine created:', toolEngineId);
    }
    
    try {
      // Step the tool engine until it finishes
      while (true) {
        const stepGoal = `deepclause_mi:step_tool_engine('${toolEngineId}', Status, Content, Payload)`;
        const stepResult = this.query(stepGoal);
        
        if (stepResult === null) {
          return { result: { error: `Failed to step tool engine` }, outputs };
        }
        
        const status = String(toJsValue(stepResult.Status));
        const content = String(toJsValue(stepResult.Content) ?? '');
        const payload = toJsValue(stepResult.Payload) as Record<string, unknown> | null;
        
        if (process.env.DEBUG_RUNNER) {
          console.log('[RUNNER] Tool engine step:', status, content?.substring(0, 100));
        }
        
        switch (status) {
          case 'finished': {
            // Tool completed - extract result from payload
            const toolResult = payload?.result ?? true;
            if (process.env.DEBUG_RUNNER) {
              console.log('[RUNNER] Tool finished with result:', JSON.stringify(toolResult).substring(0, 200));
            }
            return { result: toolResult, outputs };
          }
          
          case 'request_exec': {
            // Tool is calling exec() - handle it inline
            const execToolName = String(payload?.toolName ?? '');
            const execArgs = payload?.args as unknown[];
            
            if (process.env.DEBUG_RUNNER) {
              console.log('[RUNNER] Tool exec request:', execToolName, execArgs);
            }

            // The tool policy governs host capabilities, and an `exec/2` inside a
            // DML tool body is one. The top-level path checks this in
            // handleExec; without the same check here a tool could reach a
            // blocked host tool (`ask_user` is exempt inside checkToolPolicy).
            const policyCheck = checkToolPolicy(execToolName, runContext.toolPolicy ?? null);
            if (!policyCheck.allowed) {
              onToolEvent?.(buildToolStartEvent(execToolName, {}));
              onToolEvent?.(buildToolFailureEvent(execToolName, {}, new Error(policyCheck.reason)));
              this.postExecResult({ success: false, error: policyCheck.reason });
              break;
            }

            // Find and execute the registered tool
            const tool = registeredTools.get(execToolName);
            if (!tool) {
              // Tool not found - post failure and continue
              onToolEvent?.(buildToolStartEvent(execToolName, {}));
              onToolEvent?.(buildToolFailureEvent(execToolName, {}, new Error(`Tool not found: ${execToolName}`)));
              const postGoal = `deepclause_mi:post_exec_result('${this.sessionId}', failure, "Tool not found: ${execToolName}")`;
              this.query(postGoal);
            } else {
              let argsObj: Record<string, unknown> | null = null;
              try {
                argsObj = this.argsToObject(execArgs, tool);
                const validation = validateToolArguments(execToolName, tool.parameters, argsObj);
                if (!validation.ok) {
                  onToolEvent?.(buildToolStartEvent(execToolName, argsObj));
                  onToolEvent?.(buildToolFailureEvent(execToolName, argsObj, new Error(validation.error)));
                  this.query(`deepclause_mi:post_exec_result('${this.sessionId}', failure, ${JSON.stringify(validation.error)})`);
                  continue;
                }
                onToolEvent?.(buildToolStartEvent(execToolName, argsObj));
                const execResult = await tool.execute(argsObj, { signal: runContext.signal });
                onToolEvent?.(buildToolCompletionEvent(execToolName, argsObj, execResult));
                const postGoal = `deepclause_mi:post_exec_result('${this.sessionId}', success, ${this.toPrologTerm(execResult)})`;
                this.query(postGoal);
              } catch (error) {
                const message = error instanceof Error ? error.message : String(error);
                if (argsObj) {
                  onToolEvent?.(buildToolFailureEvent(execToolName, argsObj, error));
                }
                const postGoal = `deepclause_mi:post_exec_result('${this.sessionId}', failure, "${message.replace(/"/g, '\\"')}")`;
                this.query(postGoal);
              }
            }
            break;
          }

          case 'request_sample_token': {
            const prompt = String(toJsValue(payload?.prompt) ?? '');
            const rawAllowedTokens = toJsValue(payload?.allowedTokens);
            const allowedTokens = Array.isArray(rawAllowedTokens)
              ? rawAllowedTokens.map((token) => String(token))
              : [];
            const nestedStepId = `step_${this.stepCounter++}`;
            onToolEvent?.({ type: 'task_activity', taskState: 'started', taskDescription: prompt || 'sample_token', taskId: nestedStepId });

            try {
              const { token, usage } = await sampleSingleToken({
                prompt,
                allowedTokens,
                modelOptions: {
                  provider: this.options.provider,
                  model: this.options.model,
                  temperature: this.options.temperature,
                  baseUrl: this.options.baseUrl,
                  providerOptions: this.options.providerOptions,
                },
                signal: runContext.signal,
                llmBackend: this.options.llmBackend,
              });
              this.postSampleTokenResult({ success: true, token });
              if (usage) {
                onToolEvent?.({ type: 'usage', usage });
              }
              onToolEvent?.({ type: 'task_activity', taskState: 'completed', taskId: nestedStepId });
            } catch (error) {
              const message = error instanceof Error ? error.message : String(error);
              this.postSampleTokenResult({ success: false, error: message });
              onToolEvent?.({ type: 'task_activity', taskState: 'failed', taskId: nestedStepId });
              if (process.env.DEBUG_RUNNER) {
                console.log('[RUNNER] sample_token request failed:', message);
              }
            }
            break;
          }

          case 'request_llm': {
            const messages = this.extractMessagesFromValue(payload?.messages);
            const nestedStepId = `step_${this.stepCounter++}`;
            onToolEvent?.({ type: 'task_activity', taskState: 'started', taskDescription: summarizeLlmMessages(messages), taskId: nestedStepId });

            try {
              const { text, usage } = await generateLlmReply({
                messages,
                modelOptions: {
                  provider: this.options.provider,
                  model: this.options.model,
                  temperature: this.options.temperature,
                  maxOutputTokens: this.options.maxTokens,
                  baseUrl: this.options.baseUrl,
                  providerOptions: this.options.providerOptions,
                },
                signal: runContext.signal,
                llmBackend: this.options.llmBackend,
                resolveMedia: (refs) => this.readMediaRefs(runContext.workspacePath, refs),
              });
              this.postLlmResult({ success: true, text });
              if (usage) {
                onToolEvent?.({ type: 'usage', usage });
              }
              onToolEvent?.({ type: 'task_activity', taskState: 'completed', taskId: nestedStepId });
            } catch (error) {
              const message = error instanceof Error ? error.message : String(error);
              this.postLlmResult({ success: false, error: message });
              onToolEvent?.({ type: 'task_activity', taskState: 'failed', taskId: nestedStepId });
              if (process.env.DEBUG_RUNNER) {
                console.log('[RUNNER] llm/2 request failed:', message);
              }
            }
            break;
          }
          
          case 'request_judgment': {
            const parsed = this.parseJudgmentPayload(payload);
            const nestedStepId = `judge_${this.stepCounter++}`;
            const nestedIds = parsed.questions.map((question) => question.id);
            onToolEvent?.({
              type: 'task_activity',
              taskState: 'started',
              taskDescription: `judge[${parsed.requestedName}]: ${nestedIds.join(', ')}`,
              taskId: nestedStepId,
              judgeBackend: parsed.requestedName,
              judgeQuestionIds: nestedIds,
              judgeState: 'started',
            });
            const judgeResult = await this.completeJudgment(parsed, { signal: runContext.signal, judgeBackend: undefined });
            if (judgeResult.error) {
              this.postJudgmentResult({ success: false, error: judgeResult.error });
            } else {
              this.postJudgmentResult({ success: true, values: judgeResult.values ?? [] });
              if (judgeResult.usage) {
                onToolEvent?.({
                  type: 'usage',
                  usage: {
                    inputTokens: judgeResult.usage.inputTokens,
                    outputTokens: judgeResult.usage.outputTokens,
                    totalTokens:
                      judgeResult.usage.totalTokens ??
                      judgeResult.usage.inputTokens + judgeResult.usage.outputTokens,
                  },
                  usageSource: 'judge',
                  usageModel: judgeResult.usageModel,
                });
              }
            }
            onToolEvent?.({
              type: 'task_activity',
              taskState: judgeResult.error ? 'failed' : 'completed',
              taskId: nestedStepId,
              judgeBackend: judgeResult.backendName,
              judgeQuestionIds: judgeResult.ids,
              judgeState: judgeResult.error ? 'failed' : 'completed',
            });
            break;
          }

          case 'request_agent_loop': {
            // Tool is calling task() or prompt() - run nested agent loop
            const taskDescription = String(payload?.taskDescription ?? '');
            
            // Parse output vars
            const outputVars = decodeAgentOutputVars(payload?.outputVars);
            
            // Parse userTools for the nested agent
            const userTools: UserToolInfo[] = [];
            const rawUserTools = toJsValue(payload?.userTools);
            if (Array.isArray(rawUserTools)) {
              for (const tool of rawUserTools) {
                const toolObj = toJsValue(tool) as Record<string, unknown>;
                const toolInfo = this.parseUserToolInfo(toolObj);
                if (toolInfo) {
                  userTools.push(toolInfo);
                }
              }
            }
            
            // Parse tool scope (manual scoping via with_tools/without_tools)
            // Prolog term format: {$t: 't', whitelist: [[toolList]]} or {$t: 't', blacklist: [[toolList]]}
            const rawToolScope = toJsValue(payload?.toolScope);
            let toolScopeType: 'none' | 'whitelist' | 'blacklist' = 'none';
            let toolScopeList: string[] = [];
            
            if (rawToolScope && typeof rawToolScope === 'object' && '$t' in rawToolScope) {
              const compound = rawToolScope as Record<string, unknown>;
              // Check for {$t: 't', whitelist: ...} or {$t: 't', blacklist: ...}
              if ('whitelist' in compound) {
                toolScopeType = 'whitelist';
                // Extract tools from the nested array structure: [[toolList]]
                const args = toJsValue(compound.whitelist);
                if (Array.isArray(args) && args.length > 0) {
                  const inner = toJsValue(args[0]);
                  if (Array.isArray(inner) && inner.length > 0) {
                    const toolList = toJsValue(inner[0]);
                    if (Array.isArray(toolList)) {
                      toolScopeList = toolList.map(t => String(t));
                    }
                  }
                }
              } else if ('blacklist' in compound) {
                toolScopeType = 'blacklist';
                const args = toJsValue(compound.blacklist);
                if (Array.isArray(args) && args.length > 0) {
                  const inner = toJsValue(args[0]);
                  if (Array.isArray(inner) && inner.length > 0) {
                    const toolList = toJsValue(inner[0]);
                    if (Array.isArray(toolList)) {
                      toolScopeList = toolList.map(t => String(t));
                    }
                  }
                }
              }
            } else if (typeof rawToolScope === 'string') {
              // Simple atom 'none'
              if (rawToolScope !== 'none') {
                if (process.env.DEBUG_RUNNER) {
                  console.log('[RUNNER] Unexpected toolScope format:', rawToolScope);
                }
              }
            }
            
            // Withhold every tool that is executing at this point, not just this one
            // and whatever was passed in: a tool reached by a longer chain (tool →
            // tool → task/N) must not be offered to the agent at the end of it
            // either. `this.toolCallStack` is the authoritative stack.
            const nestedExcludedTools = [
              ...new Set([...excludedTools, ...this.toolCallStack, toolName]),
            ];
            
            // Manual scope (with_tools/without_tools). Call-stack exclusion is
            // applied inside buildAgentTools, which needs the withheld names so
            // it can declare them and refuse them with the reason.
            let scopedTools = userTools;
            if (toolScopeType === 'whitelist') {
              // Only include tools in the whitelist
              scopedTools = scopedTools.filter(t => toolScopeList.includes(t.name));
            } else if (toolScopeType === 'blacklist') {
              // Exclude tools in the blacklist
              scopedTools = scopedTools.filter(t => !toolScopeList.includes(t.name));
            }
            
            // Extract memory
            const memory = this.extractMemoryFromPayload(payload as Record<string, unknown>);
            const preparedMemory = memory;

            const nestedConversational = String(toJsValue((payload as Record<string, unknown>)?.mode) ?? '') === 'chat';
            // Nested tasks/prompts carry the same with_model scope as top-level
            // ones; resolve it through the session resolver.
            const nestedScopedModel = await this.resolveScope(
              (payload as Record<string, unknown>)?.modelSpec,
            );
            // Extract reasoning effort and recipe context for nested loops
            const nestedReasoningEffort = String(toJsValue((payload as Record<string, unknown>)?.reasoningEffort) ?? 'none');
            const nestedRecipeContext = String(toJsValue((payload as Record<string, unknown>)?.recipeContext) ?? '');

            // Build provider options for nested loop
            const nestedBaseProviderOptions = this.options.providerOptions ?? {};
            let nestedProviderOptions = nestedBaseProviderOptions;
            if (nestedReasoningEffort !== 'none' && this.options.reasoningType && this.options.reasoningType !== 'none') {
              const reasoningOpts = buildReasoningProviderOptions(
                nestedReasoningEffort,
                this.options.reasoningType,
                this.options.reasoningBudgetMap,
              );
              nestedProviderOptions = { ...nestedBaseProviderOptions, ...reasoningOpts } as typeof nestedBaseProviderOptions;
            }

            // Prepend recipe context if present
            let nestedEffectiveMemory = preparedMemory;
            if (nestedRecipeContext) {
              nestedEffectiveMemory = [
                { role: 'system', content: `Recipe guidance:\n\n${nestedRecipeContext}` },
                ...preparedMemory,
              ];
            }
            
            if (process.env.DEBUG_RUNNER) {
              console.log('[RUNNER] Tool agent loop request:', taskDescription.substring(0, 100));
              console.log('[RUNNER] Tool agent outputVars:', outputVars);
              console.log('[RUNNER] Call stack excluded tools:', nestedExcludedTools);
              console.log('[RUNNER] Tool scope:', toolScopeType, toolScopeList);
              console.log('[RUNNER] Available tools for nested agent:', scopedTools.map(t => t.name));
              console.log('[RUNNER] Memory passed to nested agent:', memory.length, 'messages');
              if (memory.length > 0) {
                console.log('[RUNNER] Memory contents:', JSON.stringify(memory, null, 2));
              }
            }
            
            // Build tools for nested agent with filtered tool list
            const nestedToolCallback = async (nestedToolName: string, nestedArgs: Record<string, unknown>) => {
                return this.executeToolIsolated(
                nestedToolName,
                nestedArgs,
                registeredTools,
                onOutput,
                  runContext,
                nestedExcludedTools,
                onToolCall,
                onToolEvent,
              );
            };
            
            const availableTools = this.buildAgentTools(
              scopedTools,
              null, // No policy override for nested
              nestedToolCallback,
              nestedExcludedTools
            );
            
            const nestedStepId = `step_${this.stepCounter++}`;
            onToolEvent?.({ type: 'task_activity', taskState: 'started', taskDescription, taskId: nestedStepId });

            try {
              // Run the nested agent loop
              const result = await runAgentLoop({
                taskDescription,
                outputVars,
                conversational: nestedConversational,
                memory: nestedEffectiveMemory,
                tools: availableTools,
                // Withheld to break a call cycle; declared to the model so a
                // call can be answered with the reason rather than "not found".
                excludedTools: nestedExcludedTools,
                capabilityTool: this.options.capabilityTool,
                modelOptions: {
                  model: nestedScopedModel?.id ?? this.options.model,
                  provider: nestedScopedModel?.provider ?? this.options.provider,
                  temperature: nestedScopedModel?.temperature ?? this.options.temperature,
                  maxOutputTokens: nestedScopedModel?.maxTokens ?? this.options.maxTokens,
                  baseUrl: this.options.baseUrl,
                  providerOptions: nestedProviderOptions,
                  target: nestedScopedModel,
                  ...(nestedReasoningEffort === 'none' ? {} : { reasoning: nestedReasoningEffort }),
                },
                streaming: this.options.streaming,
                debug: this.options.debug,
                llmBackend: this.options.llmBackend,
                resolveMedia: (refs) => this.readMediaRefs(runContext.workspacePath, refs),
                onOutput: (text) => {
                  outputs.push(text);
                  onOutput(text);
                },
                onStream: (chunk, done) => {
                  onToolEvent?.({ type: 'stream', content: chunk, done });
                },
                onReasoning: (chunk, done) => {
                  onToolEvent?.({ type: 'reasoning', content: chunk, done });
                },
                onUsage: (usage) => {
                  onToolEvent?.({ type: 'usage', usage });
                },
                onModelCallPhase: (phase) => {
                  onToolEvent?.({ type: 'model_call', modelCallState: phase, modelId: this.options.model });
                },
                onToolCall: onToolCall ?? (() => {}), // Forward tool call events to parent
                onBeforeModelCall: async (messages, lastInputTokens) => {
                  const hostCompacted = await this.applyHostCompaction(messages, lastInputTokens, onToolEvent);
                  return hostCompacted ?? messages;
                },
                onAskUser: async () => { 
                  // Nested agent loops don't support ask_user directly
                  // If needed, the tool should use exec(ask_user, ...) instead
                  return ''; 
                },
                onModelCall: runContext.onModelCall,
                signal: runContext.signal,
              });
              
              if (process.env.DEBUG_RUNNER) {
                console.log('[RUNNER] Nested agent loop completed:', result.success);
              }

              const finalizedMemory = [
                ...preparedMemory.filter((message) => message.role === 'system'),
                ...result.messages,
              ];
              
              // Post result back to tool engine
              this.postToolAgentResult(toolEngineId, result, finalizedMemory);
              onToolEvent?.({ type: 'task_activity', taskState: 'completed', taskId: nestedStepId });
            } catch (error) {
              const message = error instanceof Error ? error.message : String(error);
              if (process.env.DEBUG_RUNNER) {
                console.log('[RUNNER] Nested agent loop error:', message);
              }
              // Post failure result
              this.postToolAgentResult(toolEngineId, {
                success: false,
                outputs: [],
                variables: {},
                messages: preparedMemory.filter((message) => message.role !== 'system'),
              });
              onToolEvent?.({ type: 'task_activity', taskState: 'failed', taskId: nestedStepId });
            }
            break;
          }
          
          case 'output': {
            outputs.push(content);
            onOutput(content);
            break;
          }
          
          case 'log': {
            if (process.env.DEBUG_RUNNER) {
              console.log('[RUNNER] Tool log:', content);
            }
            break;
          }

          case 'request_proc': {
            // A DML tool reached a process primitive (self/send/receive/...).
            // Resolve it through the same host binding as the enclosing run, so
            // `self` is the process the tool is running inside, then post the
            // result back to the tool engine.
            const procPayload = (payload ?? {}) as unknown as ProcessRequestPayload;
            if (!runContext.onProcessRequest) {
              this.postProcessResult(String(procPayload.op), 'error(no_process_host)');
              break;
            }
            try {
              const procResult = await runContext.onProcessRequest(procPayload, runContext.signal);
              this.postProcessResult(procResult.key, procResult.term);
            } catch (procError) {
              const procMessage = procError instanceof Error ? procError.message : String(procError);
              this.postProcessResult(String(procPayload.op), `error(${JSON.stringify(procMessage)})`);
            }
            break;
          }
          
          case 'request_form': {
            // A DML tool reached a form primitive. Resolve it through the same
            // host registry as the enclosing run (docs/DML_FORMS.md §4).
            const formPayload = (payload ?? {}) as Record<string, unknown>;
            const event = this.handleFormRequest(formPayload, runContext.forms);
            if (event) {
              onToolEvent?.(event);
              // The host interaction must run here too: a form opened by a tool
              // (`render_form`) is the common case, and without this nothing
              // prompts and the run just blocks on the wait.
              if ((event.form?.op === 'open' || event.form?.op === 'update') && runContext.onForm) {
                await runContext.onForm(event.form);
              }
            }
            break;
          }

          case 'wait_form': {
            const formPayload = (payload ?? {}) as Record<string, unknown>;
            const formId = String(toJsValue(formPayload.formId) ?? '');
            const since = Number(toJsValue(formPayload.since) ?? 0);
            const timeoutMs = Number(toJsValue(formPayload.timeout) ?? 0);
            this.postFormResult(
              await this.handleFormWait(formId, since, timeoutMs, runContext.forms, runContext.signal),
            );
            break;
          }

          case 'wait_next': {
            // A conversation turn inside a tool (rare, but the same contract).
            const accept = String(toJsValue((payload as Record<string, unknown>)?.accept) ?? 'any');
            const item = await this.waitForChatItem(accept, runContext);
            this.postNextResult(item.term);
            break;
          }

          case 'error': {
            // A tool-engine error (a thrown body, or a tool that returned no
            // result). Report it as a failure so it is not mistaken for success.
            onToolEvent?.(buildToolFailureEvent(toolName, {}, new Error(content)));
            return { result: { error: content }, outputs };
          }
          
          default: {
            if (process.env.DEBUG_RUNNER) {
              console.log('[RUNNER] Unknown tool engine status:', status);
            }
            return { result: { error: `Unknown tool engine status: ${status}` }, outputs };
          }
        }
      }
    } finally {
      // Clean up tool engine
      const destroyGoal = `deepclause_mi:destroy_tool_engine('${toolEngineId}')`;
      this.query(destroyGoal);
      
      if (process.env.DEBUG_RUNNER) {
        console.log('[RUNNER] Tool engine destroyed:', toolEngineId);
      }
    }
  }

  private async applyHostCompaction(
    messages: MemoryMessage[],
    lastInputTokens: number | undefined,
    emit?: (event: DMLEvent) => void,
    contextWindow?: number,
  ): Promise<MemoryMessage[] | null> {
    const host = this.options.compactMessages;
    if (!host) {
      return null;
    }
    const result = await host(messages, lastInputTokens, contextWindow);
    if (result.event) {
      emit?.(result.event);
    }
    return result.messages;
  }

  private extractMessagesFromValue(rawMessages: unknown): MemoryMessage[] {
    const normalized = toJsValue(rawMessages);
    if (!Array.isArray(normalized)) {
      return [];
    }

    return normalized.map((messageValue: unknown) => {
      const msg = toJsValue(messageValue) as { role: string; content: string; media?: unknown };
      const role = String(toJsValue(msg.role) ?? 'user');
      const content = String(toJsValue(msg.content) ?? '');
      const media = this.extractMediaRefs(msg.media);

      if (role !== 'system' && role !== 'user' && role !== 'assistant') {
        return { role: 'user' as const, content, media: media.length ? media : undefined };
      }

      return { role: role as 'system' | 'user' | 'assistant', content, media: media.length ? media : undefined };
    });
  }

  /** Decode `media{path:..., mime:...}` dicts into reference-only refs. */
  private extractMediaRefs(raw: unknown): MediaRef[] {
    const value = toJsValue(raw);
    if (!Array.isArray(value)) return [];
    const refs: MediaRef[] = [];
    for (const entry of value) {
      const obj = toJsValue(entry) as { path?: unknown; mime?: unknown; mimeType?: unknown };
      const mediaPath = String(obj?.path ?? '');
      const mimeType = String(obj?.mime ?? obj?.mimeType ?? '');
      if (mediaPath && mimeType) refs.push({ path: mediaPath, mimeType });
    }
    return refs;
  }

  /** Resolve a message's reference-only media to base64 bytes (workspace files). */
  private async readMediaRefs(workspacePath: string | undefined, refs: MediaRef[]): Promise<LLMBackendMedia[]> {
    return resolveMediaRefs(workspacePath ?? process.cwd(), refs);
  }

  private extractMemoryFromPayload(rawPayload: Record<string, unknown>): MemoryMessage[] {
    const rawMemory = toJsValue(rawPayload.memory);
    return this.extractMessagesFromValue(rawMemory);
  }

  private serializeMemoryMessages(messages: MemoryMessage[]): string {
    return messages
      .map((message) => {
        const media = message.media && message.media.length > 0
          ? `, media: [${message.media
              .map((ref) => `media{path: ${this.toPrologTerm(ref.path)}, mime: ${this.toPrologTerm(ref.mimeType)}}`)
              .join(', ')}]`
          : '';
        return `message{role: ${message.role}, content: ${this.toPrologTerm(message.content)}${media}}`;
      })
      .join(', ');
  }

  /**
   * Post agent loop result back to Prolog
   */
  private postAgentResult(result: {
    success: boolean;
    outputs: string[];
    variables: Record<string, unknown>;
    messages: MemoryMessage[];
  }, fullMemory?: MemoryMessage[], error?: string): void {
    // Keys need to be quoted because they start with uppercase (Var1, Var2, etc.)
    const varsStr = Object.entries(result.variables)
      .map(([k, v]) => `'${k}': ${this.toPrologTerm(v)}`)
      .join(', ');

    // Convert messages to Prolog list format
    const messagesStr = this.serializeMemoryMessages(result.messages);
    const fullMemoryStr = this.serializeMemoryMessages(fullMemory ?? []);

    this.query(
      `deepclause_mi:post_agent_result('${this.sessionId}', ${result.success}, vars{${varsStr}}, [${messagesStr}], [${fullMemoryStr}], ${this.toPrologTerm(error ?? '')})`
    );
  }

  /**
   * Post a process primitive result back to Prolog under a named slot.
   * `term` is a raw Prolog term string, so the caller controls encoding.
   */
  /**
   * Apply a form operation and return the `form` event to emit, if any.
   * The registry owns state; the result is posted back to Prolog as a term so
   * the MI keeps the encoding, like `request_proc` (docs/DML_FORMS.md §7).
   */
  private handleFormRequest(payload: Record<string, unknown>, forms: FormRegistry | undefined): DMLEvent | undefined {
    if (!forms) {
      this.postFormResult('error(no_form_host)');
      return undefined;
    }
    const op = String(toJsValue(payload.op) ?? '');

    if (op === 'open') {
      // A caller (a harness, or a model that designed the form) may leave out the
      // boilerplate: `version`, and each field's `type`.
      const spec = normalizeSpec(toJsValue(payload.spec));
      const opened = forms.open(spec);
      this.postFormResult(`ok(${this.toPrologTerm({ formId: opened.formId, revision: opened.revision })})`);
      return {
        type: 'form',
        form: { op: 'open', formId: opened.formId, revision: opened.revision, spec, values: opened.values, issues: [] },
      };
    }

    const formId = String(toJsValue(payload.formId) ?? '');
    if (op === 'update') {
      const patch = (toJsValue(payload.patch) ?? {}) as JsonObject;
      forms.update(formId, patch);
      this.postFormResult('ok');
      const record = forms.get(formId);
      // `spec` travels with every form event: a renderer that only gets an update
      // still needs the fields to draw (and to show the issues against them).
      return record
        ? { type: 'form', form: { op: 'update', formId, revision: record.revision, spec: record.spec, patch, values: record.values, issues: record.issues } }
        : undefined;
    }
    if (op === 'errors') {
      const issues = toFormIssues(payload.issues);
      forms.setIssues(formId, issues);
      this.postFormResult('ok');
      const record = forms.get(formId);
      return record
        ? { type: 'form', form: { op: 'update', formId, revision: record.revision, spec: record.spec, values: record.values, issues } }
        : undefined;
    }
    if (op === 'close') {
      forms.close(formId, 'submitted');
      this.postFormResult('ok');
      const record = forms.get(formId);
      return { type: 'form', form: { op: 'close', formId, revision: record?.revision ?? 0, state: 'submitted' } };
    }

    this.postFormResult(`error(unknown_form_op(${op}))`);
    return undefined;
  }

  /** Await a form change and return the result term to post to Prolog. */
  /**
   * Wait for a UI change, enforcing the rules the host owns.
   *
   * A submit the rules reject comes back as `invalid` with the errors. The DML
   * side (see `mi_call(await_form(...))`) turns that into "show the errors, wait
   * again", so neither a harness nor a model ever acts on a refused submit — and
   * neither has to write the re-show loop.
   */
  private async handleFormWait(
    formId: string,
    since: number,
    timeoutMs: number,
    forms: FormRegistry | undefined,
    signal: AbortSignal | undefined,
  ): Promise<string> {
    if (!forms) return 'error(no_form_host)';
    try {
      const change = await forms.wait(formId, since, {
        timeoutMs: timeoutMs > 0 ? timeoutMs : undefined,
        signal,
      });
      // Layer 1: the spec's own constraints (required, enum, min/max, pattern).
      // Layer 2: the harness's `form_validate/2` domain rules. Both block.
      const record = forms.get(formId);
      if (record && shouldValidate(record.spec, change.action)) {
        const errors = [
          ...validateValues(record.spec, change.values),
          ...this.validateFormValues(change.values),
        ];
        if (errors.length > 0) {
          return `ok(${this.toPrologTerm({ ...change, action: 'invalid', errors })})`;
        }
      }
      return `ok(${this.toPrologTerm(change)})`;
    } catch (error) {
      const message = error instanceof Error ? error.message : String(error);
      return `error(${JSON.stringify(message)})`;
    }
  }

  /** Run the harness's `form_validate/2` and return the issue dicts it produced. */
  private validateFormValues(values: JsonObject): FormIssue[] {
    const result = this.query(
      `deepclause_mi:form_validate_values('${this.sessionId}', ${this.toPrologTerm(values)}, Issues)`,
    );
    return toFormIssues(result?.Issues);
  }

  // ---- Conversation inbox (docs/DML_CONVERSATION.md §5) ------------------

  /** Start the host's input request, unless one is already outstanding. */
  private armChatInput(options: ChatSources): boolean {
    if (this.chatInputPending) return false;
    if (!options.onInputRequired) return false;
    this.chatInputPending = options
      .onInputRequired('')
      .then((text) => {
        this.chatInputPending = null;
        // No answer means nobody is there: close the inbox, which ends a
        // conversation loop instead of spinning on empty turns.
        this.pushChatItem(
          text === undefined || text === null
            ? { kind: 'closed', term: 'closed' }
            : { kind: 'user', term: `user(${this.toPrologTerm(text)})` },
        );
      })
      .catch(() => {
        this.chatInputPending = null;
        this.pushChatItem({ kind: 'closed', term: 'closed' });
      });
    return true;
  }

  private pushChatItem(item: { kind: 'user' | 'message' | 'closed'; term: string }): void {
    this.chatInbox.push(item);
    const wake = this.chatInboxWake;
    this.chatInboxWake = null;
    wake?.();
  }

  /**
   * The next item the caller accepts; `user` skips (keeps) worker messages.
   * A closed inbox is the last resort: a message that arrived is worth more than
   * "nobody is typing", so it is handed out only when nothing else is queued.
   */
  private takeChatItem(accept: string): { kind: 'user' | 'message' | 'closed'; term: string } | undefined {
    const open = this.chatInbox.findIndex(
      (item) => item.kind !== 'closed' && (accept === 'any' || item.kind === 'user'),
    );
    if (open >= 0) return this.chatInbox.splice(open, 1)[0];
    const closed = this.chatInbox.findIndex((item) => item.kind === 'closed');
    return closed >= 0 ? this.chatInbox.splice(closed, 1)[0] : undefined;
  }

  /**
   * Wait for the next inbox item: the person's message, or one a worker sent this
   * session. The mailbox is polled with a short timeout rather than held open, so
   * a run that ends mid-wait leaves no receiver behind.
   */
  private async waitForChatItem(
    accept: string,
    options: ChatSources,
  ): Promise<{ kind: 'user' | 'message' | 'closed'; term: string }> {
    for (;;) {
      const ready = this.takeChatItem(accept);
      if (ready && ready.kind !== 'closed') return ready;

      if (ready?.kind === 'closed') {
        // The person is gone, but a worker's message may still be in flight: give
        // the mailbox one last chance so closing the input does not swallow it.
        await this.pollChatMessage(options);
        return this.takeChatItem(accept) ?? ready;
      }

      const wake = new Promise<void>((resolve) => {
        this.chatInboxWake = resolve;
      });
      await Promise.race([wake, this.pollChatMessage(options)]);
    }
  }

  /** One mailbox poll, so the inbox sees worker messages as they arrive. */
  private async pollChatMessage(options: ChatSources): Promise<void> {
    if (!options.onProcessRequest) {
      await new Promise<void>((resolve) => setTimeout(resolve, 200));
      return;
    }
    try {
      const result = await options.onProcessRequest({ op: 'receive', timeout: 200 }, options.signal);
      if (result.term.startsWith('ok(')) {
        // `ok(<term>)` — the message a worker sent to this session.
        this.pushChatItem({ kind: 'message', term: `message(${result.term.slice(3, -1)})` });
      }
    } catch {
      // No process host in this run: the person is the only source.
      await new Promise<void>((resolve) => setTimeout(resolve, 200));
    }
  }

  /** Post the conversation inbox item back to Prolog under its slot. */
  private postNextResult(term: string): void {
    this.query(`deepclause_mi:post_next_result('${this.sessionId}', ${term})`);
  }

  /** Post a form primitive result back to Prolog under the form slot. */
  private postFormResult(term: string): void {
    this.query(`deepclause_mi:post_form_result('${this.sessionId}', ${term})`);
  }

  private postProcessResult(key: string, term: string): void {
    const atom = /^[a-z][A-Za-z0-9_]*$/.test(key) ? key : `'${key.replace(/'/g, "''")}'`;
    this.query(`deepclause_mi:post_proc_result('${this.sessionId}', ${atom}, ${term})`);
  }

  /**
   * Post exec result back to Prolog
   */
  private postExecResult(result: {
    success: boolean;
    result?: unknown;
    error?: string;
  }): void {
    if (result.success) {
      const termStr = this.toPrologTerm(result.result);
      this.query(
        `deepclause_mi:post_exec_result('${this.sessionId}', success, ${termStr})`
      );
    } else {
      const escapedErr = this.toPrologTerm(result.error ?? 'Unknown error');
      this.query(
        `deepclause_mi:post_exec_result('${this.sessionId}', failure, ${escapedErr})`
      );
    }
  }

  /**
   * Post one-token sampling result back to Prolog
   */
  private postSampleTokenResult(result: {
    success: boolean;
    token?: string;
    error?: string;
  }): void {
    if (result.success) {
      const token = this.toPrologTerm(result.token ?? '');
      this.query(
        `deepclause_mi:post_sample_token_result('${this.sessionId}', success, ${token})`
      );
    } else {
      const error = this.toPrologTerm(result.error ?? 'Unknown error');
      this.query(
        `deepclause_mi:post_sample_token_result('${this.sessionId}', failure, ${error})`
      );
    }
  }

  /**
   * Post direct llm/2 result back to Prolog
   */
  private postLlmResult(result: {
    success: boolean;
    text?: string;
    error?: string;
  }): void {
    if (result.success) {
      const text = this.toPrologTerm(result.text ?? '');
      this.query(
        `deepclause_mi:post_llm_result('${this.sessionId}', success, ${text})`
      );
    } else {
      const error = this.toPrologTerm(result.error ?? 'Unknown error');
      this.query(
        `deepclause_mi:post_llm_result('${this.sessionId}', failure, ${error})`
      );
    }
  }

  /**
   * Post tool engine agent loop result back to Prolog
   */
  private postToolAgentResult(
    toolEngineId: string,
    result: {
      success: boolean;
      outputs: string[];
      variables: Record<string, unknown>;
      messages: MemoryMessage[];
    },
    fullMemory?: MemoryMessage[],
  ): void {
    // Keys need to be quoted because they start with uppercase (Var1, Var2, etc.)
    const varsStr = Object.entries(result.variables)
      .map(([k, v]) => `'${k}': ${this.toPrologTerm(v)}`)
      .join(', ');

    // Convert messages to Prolog list format
    const messagesStr = this.serializeMemoryMessages(result.messages);
    const fullMemoryStr = this.serializeMemoryMessages(fullMemory ?? []);

    this.query(
      `deepclause_mi:post_tool_agent_result('${this.sessionId}', '${toolEngineId}', ${result.success}, vars{${varsStr}}, [${messagesStr}], [${fullMemoryStr}])`
    );
  }

  /** SDK-internal ask_user tool used by exec(ask_user(...)) in DML. */
  private internalAskUserTool(options: InternalRunOptions): ToolDefinition {
    return {
      description: 'Ask the user for input or clarification',
      parameters: {
        type: 'object',
        properties: {
          prompt: { type: 'string', description: 'The question or prompt to show the user' },
        },
        required: ['prompt'],
      },
      execute: async (args) => {
        const prompt = String(args.prompt ?? args.arg1 ?? '');
        if (!prompt) {
          return { error: 'No prompt provided to ask_user' };
        }
        const response = await options.onInputRequired(prompt);
        if (response === undefined || response === null) {
          return { cancelled: true };
        }
        return { user_response: response };
      },
    };
  }

  /**
   * Provide user input to waiting Prolog
   */
  private provideInput(input: string): void {
    const escaped = input.replace(/\\/g, '\\\\').replace(/"/g, '\\"');
    this.query(
      `deepclause_mi:provide_input('${this.sessionId}', "${escaped}")`
    );
  }

  /** Signal a waiting input/2 that no human is available. */
  private cancelInput(): void {
    this.query(`deepclause_mi:provide_input_cancelled('${this.sessionId}')`);
  }

  /**
   * Execute a Prolog query
   */
  private readonly scopedModels = new Map<string, ResolvedModel>();

  /**
   * Resolve a `with_model/2` spec to a model profile (cached). Returns undefined
   * for a `default`/absent scope (use the session model).
   */
  private async resolveScope(rawSpec: unknown): Promise<ResolvedModel | undefined> {
    const spec = parseModelSpec(rawSpec);
    if (spec === 'default') {
      return undefined;
    }
    const key = JSON.stringify(spec);
    const cached = this.scopedModels.get(key);
    if (cached) {
      return cached;
    }
    const resolver = this.options.modelResolver;
    if (!resolver) {
      throw new Error('with_model is unavailable: no model resolver is configured');
    }
    const resolved = await resolver.resolve(spec);
    this.scopedModels.set(key, resolved);
    return resolved;
  }

  private query(goal: string): Record<string, unknown> | null {
    try {
      const q = this.swipl.prolog.query(goal);
      const result = q.once();
      return result as Record<string, unknown> | null;
    } catch (error) {
      console.error(`Prolog query failed: ${goal}`, error);
      return null;
    }
  }

  /**
   * Cleanup resources
   */
  private cleanup(): void {
    if (this.frames.size > 0) {
      try {
        // destroy_engine/1 ends every frame registered for the session and
        // retracts the session's dynamic state.
        this.query(`deepclause_mi:destroy_engine('${this.sessionId}')`);
      } catch {
        // Ignore cleanup errors
      }
      this.frames.clear();
      this.defaultFrameId = null;
    }
  }

  /**
   * Dispose runner
   */
  async dispose(): Promise<void> {
    this.cleanup();
  }
}

function summarizeLlmMessages(messages: Array<{ role: string; content: string }>): string {
  if (messages.length === 0) return 'llm()';
  const last = messages[messages.length - 1];
  const text = typeof last.content === 'string' ? last.content : '';
  const summary = text.replace(/\s+/g, ' ').trim();
  if (!summary) return `llm(${messages.length} messages)`;
  return summary.length > 80 ? summary.slice(0, 77) + '...' : summary;
}
