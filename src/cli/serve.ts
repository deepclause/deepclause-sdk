import type { Command } from 'commander';
import * as path from 'node:path';
import * as fs from 'node:fs/promises';
import { createPiBackend, THINKING_LEVELS } from '../repl/backend.js';
import { resolveModelSlotConfig, DEFAULT_MODEL_IDS, DEFAULT_TEMPERATURES } from '../system/config/model-slots.js';
import { resolveWorkbenchPolicy } from '../work/index.js';
import { startServe } from '../serve/server.js';
import { createServeEnvBackend } from '../serve/backend.js';
import { PiModelResolver, EnvModelResolver, type ModelResolver } from '../repl/model-resolver.js';

const positive = (text: string) => {
  const number = Number(text); if (!Number.isSafeInteger(number) || number < 1) throw new Error('Expected a positive integer'); return number;
};
export function registerServeCommand(program: Command): void {
  program.command('serve [file]')
    .description('Serve one validated Work harness over HTTP with a bundled web interface')
    .option('--harness [name]', 'Stored SDK harness (default: main; .deepclause/repl, then .pi/deepclause/repl)')
    .option('--workspace <path>', 'Workspace root', '.')
    .option('--state-dir <path>', 'Workspace-relative private serve state', '.pi/deepclause/serve')
    .option('--harness-root <path>', 'Provision a clean workspace from this harness deployment directory')
    .option('--host <host>', 'Bind IP or hostname (use 0.0.0.0 for all IPv4 interfaces)', '127.0.0.1')
    .option('--port <port>', 'HTTP port', '8080')
    .option('--public-url <url>', 'Canonical external origin (required on non-loopback unless both request checks are disabled)')
    .option('--no-host-check', 'Disable expected Host validation (reduces DNS-rebinding protection)')
    .option('--no-origin-check', 'Disable supplied Origin validation (reduces cross-origin protection; does not enable CORS)')
    .option('--token-env <name>', 'Read bearer token from this environment variable')
    .option('--redact <regex>', 'Redact matching journal text (repeatable)', (value: string, previous: string[]) => [...previous, value], [])
    .option('--backend <kind>', 'Model backend (pi|env)', 'pi')
    .option('--model <model>', 'Model selection (pi provider/model or env provider:model)')
    .option('--thinking <level>', 'pi reasoning level')
    .option('--tools <names>', 'Host capabilities (comma-separated; bash by default)')
    .option('--no-tools', 'Disable shell execution; read-only file presentation and explicitly granted workflow delivery remain available')
    .option('--sandbox', 'Use AgentVM for bash')
    .option('--allow-network', 'Allow AgentVM outbound TCP/UDP networking (off by default)')
    .option('--no-allow-network', 'Disable AgentVM networking')
    .option('--allow-previews', 'Allow isolated HTTP app previews from VM ports (requires --sandbox --allow-network)')
    .option('--preview-host [hostname]', 'Hostname browsers reach per-app preview ports through; omit the value to use the --public-url hostname')
    .option('--require-sandbox', 'Fail unless the shell backend is sandboxed')
    .option('--max-sessions <count>', 'Maximum live sessions', positive, 8)
    .option('--operation-timeout <ms>', 'Foreground wall-clock limit', positive, 600000)
    .action(async (file: string | undefined, args: Record<string, any>) => {
      try {
        if (!file && !args.harness) throw new Error('Supply a DML file or --harness [name].');
        if (file && args.harness) throw new Error('Choose a DML file or --harness [name], not both.');
        const harness = args.harness === true ? 'main' : args.harness;
        if (args.allowNetwork !== undefined && !args.sandbox) throw new Error('--allow-network requires --sandbox');
        if (args.allowPreviews && (!args.sandbox || !args.allowNetwork)) throw new Error('--allow-previews requires --sandbox --allow-network');
        if (!['pi', 'env'].includes(args.backend)) throw new Error('--backend must be pi or env');
        if (args.thinking && !(THINKING_LEVELS as readonly string[]).includes(args.thinking)) throw new Error('Invalid --thinking level');
        const port = Number(args.port); if (!Number.isInteger(port) || port < 0 || port > 65535) throw new Error('Invalid port');
        const tools = args.tools === false ? [] : typeof args.tools === 'string' ? args.tools.split(',').map(name => name.trim()).filter(Boolean) : ['bash'];
        if (tools.some((name: string) => name !== 'bash')) throw new Error('Only bash is a supported host capability');
        const workspace = await fs.realpath(path.resolve(args.workspace));
        // Runtime limits only. Never load the standalone CLI's legacy config path.
        const configFile = path.join(workspace, '.pi/deepclause/config.json');
        let config: unknown = {};
        try { config = JSON.parse(await fs.readFile(configFile, 'utf8')); }
        catch (error) { if ((error as NodeJS.ErrnoException).code !== 'ENOENT') throw error; }
        const policy = resolveWorkbenchPolicy(config);
        const token = args.tokenEnv ? process.env[args.tokenEnv] : undefined;
        if (args.tokenEnv && !token) throw new Error('Token environment variable is empty');
        let model: string; let provider: 'openai' | 'anthropic' | 'google' | 'openrouter';
        let contextWindow: number | undefined;
        let backend;
        let modelResolver: ModelResolver;
        if (args.backend === 'pi') {
          const pi = await createPiBackend({ model: args.model, thinkingLevel: args.thinking });
          backend = pi.backend; model = pi.modelId.split('/').slice(1).join('/') || pi.modelId;
          provider = pi.provider as typeof provider; contextWindow = pi.contextWindow;
          modelResolver = new PiModelResolver(pi.registry);
          if (pi.warning) process.stderr.write(`[deepclause] ${pi.warning}\n`);
        } else {
          const resolved = resolveModelSlotConfig({ models: DEFAULT_MODEL_IDS, temperatures: DEFAULT_TEMPERATURES }, 'run', { modelId: args.model ?? 'openai:gpt-4o' });
          model = resolved.model; provider = resolved.provider; contextWindow = resolved.contextWindow;
          if (args.thinking && !resolved.reasoning) process.stderr.write(`[deepclause] ${provider}:${model} does not declare reasoning support; --thinking is ignored.\n`);
          backend = createServeEnvBackend(provider, model, {
            reasoningType: resolved.reasoningType,
            reasoningBudgetMap: resolved.reasoningBudgetMap,
            thinkingLevel: args.thinking,
          });
          modelResolver = new EnvModelResolver(provider);
        }
        const serve = await startServe({ file, harness, workspace, stateDir: args.stateDir, harnessRoot: args.harnessRoot,
          host: args.host, port, publicUrl: args.publicUrl, hostCheck: args.hostCheck, originCheck: args.originCheck,
          token, backend, model, provider, contextWindow, modelResolver,
          tools, sandbox: args.sandbox, network: args.allowNetwork ?? false, allowPreviews: args.allowPreviews, previewHost: args.previewHost, requireSandbox: args.requireSandbox,
          maxSessions: args.maxSessions, operationTimeoutMs: args.operationTimeout, redactions: args.redact,
          gasLimit: policy.gasLimit, maxDepth: policy.maxDepth, maxModelCalls: policy.maxModelCalls,
          providerConcurrency: policy.providerConcurrency, compaction: policy.compaction,
          onDiagnostic: message => process.stderr.write(`[serve] ${message}\n`),
        });
        process.stdout.write(`DeepClause Work server: ${serve.url}/#token=${encodeURIComponent(serve.token)}\nListening: ${args.host}:${serve.address.port}\nModel: ${provider}/${model}\nState: ${serve.stateDir}\nShell backend: ${serve.capabilities.executionBackend} (${serve.capabilities.sandbox ? 'sandboxed' : 'not sandboxed'})\nVM network: ${args.allowNetwork ? 'allowed' : 'disabled'} · App previews: ${args.allowPreviews ? (args.previewHost ? `HTTP on ${args.previewHost}:<port>` : 'loopback HTTP only') : 'disabled'}.\nTrusted users only. Shell sandboxing is not multi-tenant isolation. Host capabilities: ${tools.join(', ') || 'none'}.\n`);
        process.stdout.write(`HTTP request checks: Host ${args.hostCheck === false ? 'disabled' : 'enabled'} · Origin ${args.originCheck === false ? 'disabled' : 'enabled'}.\n`);
        if (args.hostCheck === false || args.originCheck === false) process.stderr.write('[serve] Warning: disabling Host/Origin checks reduces DNS-rebinding/cross-origin protection. Bearer authentication remains required; CORS is not enabled.\n');
        let shuttingDown = false;
        const shutdown = () => { if (shuttingDown) return; shuttingDown = true; void serve.close().catch(error => { process.stderr.write(String(error) + '\n'); process.exitCode = 1; }); };
        process.once('SIGINT', shutdown); process.once('SIGTERM', shutdown);
      } catch (error) { process.stderr.write(`serve: ${String(error)}\n`); process.exitCode = 1; }
    });
}
