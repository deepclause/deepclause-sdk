/**
 * REPL capability host tools.
 *
 * The only capability tool is **`bash`**, registered through the SDK's shell
 * manager and sandbox config. Everything else the model needs (file I/O,
 * search, fetching) is DML language, a linked script run through `bash`, or the
 * human-in-the-loop channel (`ask_user` / `input/2`). `--tools`/`--no-tools`
 * control whether `bash` is registered.
 */

import {
  createShellManager,
  describeShellExecutionBackend,
  type ExecutionEnvironment,
  type HostShellConfig,
} from '../system/runtime/shell-manager.js';
import { createShellToolEventBridge } from '../system/runtime/shell-tool-events.js';
import { zoneOffsetSeconds } from '../system/timezone.js';
import type { DMLEvent, ToolDefinition } from '../types.js';

export const DEFAULT_REPL_TOOLS = ['bash'] as const;

export interface ReplToolsetOptions {
  workspacePath: string;
  sandbox?: boolean;
  network?: boolean;
  hostConfig?: HostShellConfig;
  /** Capability tool names to register. `null`/empty means no capability tools. */
  toolNames?: string[] | null;
  signal?: AbortSignal;
  onEvent?: (event: DMLEvent) => void;
  onSandboxReset?: () => void;
  /** Explicit serve-only app publication; never an arbitrary host/URL proxy. */
  previews?: { open(port: number, signal?: AbortSignal): Promise<unknown>; close(port: number): unknown };
}

export interface ReplToolset {
  tools: Map<string, ToolDefinition>;
  /** Catalog text injected into the meta prompt. */
  catalog: string;
  /**
   * How shell commands will actually run here. The caller passes this to the
   * session so the harness `require_sandbox` check, the model's environment
   * block and this toolset all agree on one answer.
   */
  environment: ExecutionEnvironment;
  forwardPort(port: number, signal?: AbortSignal): Promise<number>;
  removePortForward(port: number): void;
  dispose(): Promise<void>;
}

/**
 * Describe the `bash` tool, including where it runs.
 *
 * The agent has to reconcile two surfaces — its own tools and DML's `exec` — and
 * they must not disagree about what a path means. So the description states the
 * one name, and states whether anything is actually isolated, rather than
 * letting the agent assume a sandbox is there.
 */
export function describeBashTool(environment: ExecutionEnvironment): string {
  const isolation = environment.kind === 'clean-room'
    ? 'There is NO sandbox: commands run as your user account, and anything you '
      + 'write outside the workspace is real and persists.'
    : `Isolated by ${environment.description}.`;
  return [
    'Run a shell command in the session workspace.',
    'Your working directory is the workspace, and /workspace names that same '
      + 'directory (DML uses the same name), so out/report.txt and '
      + '/workspace/out/report.txt are one file.',
    'Only files under the workspace are shared with the host. For scratch use '
      + '"$TMPDIR" (a per-session directory), not a fixed path like /tmp.',
    isolation,
  ].join(' ');
}

/** Human-readable catalog of the registered capability tools. */
export function buildToolCatalog(tools: Map<string, ToolDefinition>): string {
  // Runtime support such as the host clock/zone lookup is never a capability.
  const visible = [...tools].filter(([, tool]) => !tool.internal);
  if (visible.length === 0) {
    return 'No capability host tools are registered. Use DML/Prolog only. Shell, Python and retrieval are unavailable; writing a script does not grant execution.';
  }
  const lines: string[] = [];
  for (const [name, tool] of visible) {
    const properties = tool.parameters?.properties ?? {};
    const params = Object.keys(properties).join(', ') || 'none';
    lines.push(`- ${name}: ${tool.description} (parameters: ${params})`);
  }
  lines.push('');
  lines.push('DML file I/O always uses the MI predicates (open/3, close/1, read_string/3, write/2, write_file/2, read_file/2, append_file/2); it is not a host tool.');
  return lines.join('\n');
}

/**
 * Join an argv list into a shell command, quoting every element.
 *
 * This is what makes `exec(bash(argv: [...]))` worth having: the author passes
 * values as a list and never writes a quote, so data containing spaces, quotes,
 * `$`, backticks, `;` or newlines cannot escape into the command. It still runs
 * through the same launch plan, so the sandbox and wrapper are unchanged.
 *
 * POSIX single-quote quoting: wrap in `'`, and end/restart the quote around any
 * embedded `'` (`'\''`).
 */
export function quoteArgv(argv: readonly string[]): string {
  return argv.map((item) => `'${item.replace(/'/g, `'\\''`)}'`).join(' ');
}

export async function createReplToolset(options: ReplToolsetOptions): Promise<ReplToolset> {
  const requested = options.toolNames === null
    ? []
    : options.toolNames ?? [...DEFAULT_REPL_TOOLS];
  const environment = describeShellExecutionBackend(options.sandbox, options.hostConfig ?? {});
  const tools = new Map<string, ToolDefinition>();
  let shell = requested.includes('bash')
    ? createShellManager({
      workspacePath: options.workspacePath,
      sandbox: options.sandbox,
      network: options.network,
      hostConfig: options.hostConfig,
      onSandboxReset: options.onSandboxReset,
    })
    : null;

  // Clock support, not a host capability: the WASM Prolog has no tzdata, so
  // DML asks the host to resolve an IANA zone to the integer offset its
  // `stamp_date_time/3` understands. Always registered (even with --no-tools).
  tools.set('dc_timezone', {
    description: 'Internal clock support: resolve an IANA time zone to its offset east of UTC (seconds) at one epoch timestamp. No filesystem, network or model access.',
    parameters: {
      type: 'object',
      properties: {
        zone: { type: 'string', description: 'IANA zone name (Asia/Shanghai, America/New_York) or Local for the host zone.' },
        stamp: { type: 'number', description: 'Epoch timestamp in seconds (see get_time/1).' },
      },
      required: ['zone', 'stamp'],
      additionalProperties: false,
    },
    internal: true,
    execute: async args => {
      // Return the failure as data: a thrown tool error becomes a silent
      // Prolog failure, and a bad zone name must say why it failed.
      try { return zoneOffsetSeconds(args.zone, args.stamp); }
      catch (error) { return { zone: String(args.zone ?? ''), error: String((error as Error)?.message ?? error) }; }
    },
  });

  if (shell) {
    const shellManager = shell;
    tools.set('bash', {
      description: describeBashTool(environment) + (environment.kind === 'agentvm' ? (options.network ? ' VM outbound TCP/UDP networking is allowed.' : ' VM networking is disabled.') : '') + (options.previews ? ' Publish a running VM HTTP app with previewPort (1024..65535), or close its exposure with closePreviewPort. Use these instead of command/argv. Apps must listen on 0.0.0.0. View in the Work Apps panel.' : ''),
      parameters: {
        type: 'object',
        properties: {
          command: { type: 'string', description: 'Shell command to execute.' },
          argv: {
            type: 'array',
            description: 'Command and arguments as a list, quoted by the runtime. '
              + 'Prefer this over `command` when any argument is data.',
          },
          ...(options.previews ? {
            previewPort: { type: 'integer', description: 'Publish an HTTP app already listening on this VM port (1024..65535).' },
            closePreviewPort: { type: 'integer', description: 'Close publication of this VM app port; does not stop its guest server.' },
          } : {}),
          timeoutMs: {
            type: 'integer',
            description: 'Wall-clock timeout in milliseconds (optional; overrides DC_HOST_SHELL_TIMEOUT_MS).',
          },
        },
      },
      execute: async (args, context) => {
        if (args.previewPort !== undefined || args.closePreviewPort !== undefined) {
          if (!options.previews) throw new Error('App previews are disabled; serve requires --allow-previews');
          if ((args.previewPort !== undefined && args.closePreviewPort !== undefined) || args.command !== undefined || args.argv !== undefined) throw new Error('Choose one app action or a shell command');
          if (context?.signal?.aborted) throw new Error('Cancelled');
          return args.previewPort !== undefined ? options.previews.open(args.previewPort as number, context?.signal) : options.previews.close(args.closePreviewPort as number);
        }
        const argv = Array.isArray(args.argv)
          ? args.argv.map((item) => String(item))
          : undefined;
        const command = argv && argv.length > 0
          ? quoteArgv(argv)
          : String(args.command ?? args.arg1 ?? '');
        const timeoutMs = typeof args.timeoutMs === 'number' && Number.isFinite(args.timeoutMs) && args.timeoutMs > 0
          ? args.timeoutMs
          : undefined;
        // Prefer the per-turn signal the runner/agent loop passes so Ctrl-C
        // terminates the running command (fall back to a startup signal).
        return shellManager.exec(
          command,
          context?.signal ?? options.signal,
          createShellToolEventBridge({
            toolName: 'bash',
            toolArgs: timeoutMs === undefined ? { command } : { command, timeoutMs },
            emit: options.onEvent,
          }),
          { timeoutMs },
        );
      },
    });
  }

  return {
    tools,
    catalog: buildToolCatalog(tools),
    environment,
    forwardPort: async (port, signal) => {
      if (!shell?.forwardPort) throw new Error('App previews require AgentVM with bash enabled');
      return shell.forwardPort(port, signal);
    },
    removePortForward: port => shell?.removePortForward?.(port),
    dispose: async () => {
      if (shell) {
        await shell.dispose();
        shell = null;
      }
    },
  };
}
