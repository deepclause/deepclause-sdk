import * as http from 'node:http';
import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import { randomBytes, randomUUID, timingSafeEqual } from 'node:crypto';
import { HistoryStore, assertHarnessName } from '../repl/history.js';
import { createLimitedBackend } from '../repl/backend.js';
import { LiveSession, type SessionOptions } from './sessions.js';
import { EventJournal, atomicJson } from './storage.js';
import type { SessionView, EventRecord, Operation, ManagedProcess } from './protocol.js';
import { workInvocation } from '../work/index.js';
import { buildApiDocumentation } from './api-docs.js';
import { readNamedHarness } from './harness.js';

export interface ServeOptions extends Omit<SessionOptions, 'stateDir' | 'harness' | 'source' | 'snapshot' | 'transient' | 'resume' | 'sessionKind' | 'workflow'> {
  file?: string;
  harness?: string;
  stateDir?: string;
  host?: string;
  port?: number;
  publicUrl?: string;
  token?: string;
  maxSessions?: number;
  providerConcurrency?: number;
  onDiagnostic?: (message: string) => void;
}
class HttpError extends Error { constructor(readonly status: number, message: string) { super(message); } }
const fail = (status: number, message: string): never => { throw new HttpError(status, message); };
const identifier = (value: string) => /^[A-Za-z0-9_-]{1,100}$/.test(value) ? value : fail(400, 'Invalid identifier');

/** Reject symlinks in state paths. They contain credentials-adjacent private data. */
async function privateDirectory(workspace: string, relative: string): Promise<string> {
  const target = path.resolve(workspace, relative);
  const relativeTarget = path.relative(workspace, target);
  if (!relativeTarget || relativeTarget === '..' || relativeTarget.startsWith('..' + path.sep) || path.isAbsolute(relativeTarget)) throw new Error('State directory must be inside the workspace');
  let directory = workspace;
  for (const part of path.relative(workspace, target).split(path.sep)) {
    directory = path.join(directory, part);
    try { await fs.mkdir(directory, { mode: 0o700 }); } catch (error) { if ((error as NodeJS.ErrnoException).code !== 'EEXIST') throw error; }
    const stat = await fs.lstat(directory);
    if (!stat.isDirectory() || stat.isSymbolicLink()) throw new Error('State directories must not be symlinks');
  }
  return target;
}
async function jsonBody(request: http.IncomingMessage): Promise<Record<string, unknown>> {
  if (!request.headers['content-type']?.startsWith('application/json')) fail(415, 'Content-Type must be application/json');
  const text = await new Promise<string>((resolve, reject) => {
    const chunks: Buffer[] = []; let size = 0; let exceeded = false;
    request.on('data', (chunk: Buffer) => {
      size += chunk.length;
      if (exceeded) return;
      if (size > 256 * 1024) { exceeded = true; chunks.length = 0; reject(new HttpError(413, 'Request body exceeds 256 KiB')); return; }
      chunks.push(chunk);
    });
    request.on('end', () => { if (!exceeded) resolve(Buffer.concat(chunks).toString('utf8')); });
    request.on('error', reject);
    request.on('aborted', () => reject(new HttpError(400, 'Request body interrupted')));
  });
  let value: unknown;
  try { value = JSON.parse(text); } catch { fail(400, 'Invalid JSON'); }
  if (!value || typeof value !== 'object' || Array.isArray(value)) fail(400, 'Expected a JSON object');
  return value as Record<string, unknown>;
}
function numberParam(value: string | null, fallback: number, max = Number.MAX_SAFE_INTEGER): number {
  if (value === null) return fallback;
  const number = Number(value);
  if (!Number.isSafeInteger(number) || number < 0 || number > max) fail(400, 'Invalid pagination parameter');
  return number;
}

export async function startServe(options: ServeOptions) {
  const workspace = await fs.realpath(path.resolve(options.workspace));
  const host = options.host ?? '127.0.0.1';
  const local = ['127.0.0.1', 'localhost', '::1'].includes(host);
  if (options.token !== undefined && (options.token.length < 24 || /\s/.test(options.token))) throw new Error('Bearer tokens must contain at least 24 non-whitespace characters.');
  if (!local && (!options.token || options.token.length < 24)) throw new Error('Non-loopback serving requires an explicit token of at least 24 characters.');
  if (!local && !options.publicUrl) throw new Error('Non-loopback serving requires --public-url for Host/Origin validation.');
  if (options.publicUrl && !/^https?:\/\//.test(options.publicUrl)) throw new Error('Public URL must use http or https');
  if (options.maxSessions !== undefined && (!Number.isSafeInteger(options.maxSessions) || options.maxSessions < 1)) throw new Error('maxSessions must be positive');
  if (options.tools?.some(name => name !== 'bash')) throw new Error('Only bash is a supported host capability');
  const token = options.token ?? randomBytes(32).toString('base64url');
  const redactions = [token.replace(/[.*+?^${}()|[\]\\]/g, '\\$&'), ...(options.redactions ?? [])];
  for (const pattern of redactions) new RegExp(pattern, 'g'); // Validate before acquiring state ownership.
  const stateDir = await privateDirectory(workspace, options.stateDir ?? '.pi/deepclause/serve');
  for (const name of ['events.jsonl', 'server.lock', 'sessions']) {
    const stat = await fs.lstat(path.join(stateDir, name)).catch(() => undefined);
    if (stat?.isSymbolicLink()) throw new Error('Serve state files must not be symlinks');
  }
  const lockFile = path.join(stateDir, 'server.lock');
  let lock: fs.FileHandle;
  try { lock = await fs.open(lockFile, 'wx', 0o600); }
  catch { throw new Error(`Serve state is already locked: ${lockFile}. After a crash, verify no server is running before removing this lock.`); }
  try { await lock.writeFile(JSON.stringify({ pid: process.pid, startedAt: new Date().toISOString() })); }
  catch (error) { await lock.close(); await fs.rm(lockFile, { force: true }); throw error; }
  const sessions = new Map<string, LiveSession>();
  const archived = new Map<string, SessionView>();
  const diagnostics: string[] = [];
  const journal = new EventJournal(path.join(stateDir, 'events.jsonl'), { redact: redactions, onDiagnostic: message => {
    diagnostics.push(message); if (diagnostics.length > 20) diagnostics.shift(); options.onDiagnostic?.(message);
  } });
  let server: http.Server | undefined;
  let closing = false;
  let shutdownPromise: Promise<void> | undefined;
  let opening = 0;
  let diagram: { id: string; sessionId?: string; runtime?: LiveSession; cancelled: boolean } | undefined;
  const diagramCache = new Map<string, unknown>();
  let diagramTask: Promise<void> = Promise.resolve();
  const streams = new Set<http.ServerResponse>();
  const backend = createLimitedBackend(options.backend, options.providerConcurrency ?? 4);
  let runtimeOptions: SessionOptions;
  let publicOrigin = '';
  let initial: LiveSession;
  const continuing = new Map<string, Promise<SessionView>>();
  const archivedWrites = new Map<string, Promise<void>>();
  const event = (kind: string, payload: unknown, sessionId?: string, operationId?: string) => journal.append({ kind, payload, sessionId, operationId });
  const live = (id: string): LiveSession => sessions.get(identifier(id)) ?? fail(404, 'No live runtime. Continue the saved agent conversation first, or start a new workflow run.');
  const view = (id: string): SessionView => sessions.get(identifier(id))?.publicView() ?? archived.get(id) ?? fail(404, 'Unknown session');
  const directory = (id: string) => path.join(stateDir, 'sessions', identifier(id));
  async function newSession(title?: string, workflow?: string, restored?: { view: SessionView; processes: ManagedProcess[]; messages?: Array<{ role: string; content: string }> }) {
    if (closing) fail(503, 'Server is shutting down');
    if ([...sessions.values()].filter(item => item.view.state === 'ready' || item.view.state === 'interrupted').length + opening >= (options.maxSessions ?? 8)) fail(429, 'Live-session limit reached; close an existing session.');
    if (!workflow && initial.spec.shell?.kind !== 'agent') fail(409, 'This harness is workflow-only; start a workflow execution instead of an agent conversation.');
    opening++;
    const session = new LiveSession({ ...runtimeOptions, harness: restored?.view.harness ?? runtimeOptions.harness, sessionKind: workflow ? 'workflow' : 'agent', workflow, resume: Boolean(restored) }, journal, restored);
    sessions.set(session.id, session);
    try { await session.open(); if (title) await session.rename(title); return session; }
    catch (error) { await session.close(); sessions.delete(session.id); throw error; }
    finally { opening--; }
  }
  async function continueAgent(id: string): Promise<SessionView> {
    identifier(id);
    if (continuing.has(id)) return continuing.get(id)!;
    const job = (async () => {
      await archivedWrites.get(id);
      const saved = structuredClone(view(id));
      if (saved.kind !== 'agent') fail(409, 'Workflow execution sessions cannot become agent conversations. Start a new agent conversation.');
      if (sessions.get(id)?.view.state === 'ready') return sessions.get(id)!.publicView();
      // The deployment hash pins code/contract/scripts. A file basename and a
      // named slot can label that same program differently; retain the original
      // history namespace rather than treating its label as program identity.
      if (saved.hash !== initial.spec.hash) fail(409, 'This conversation belongs to a different deployment snapshot. Start a new agent conversation; the saved history is preserved.');
      const history = new HistoryStore(workspace, id, { dir: path.relative(workspace, path.join(directory(id), 'history')) }, saved.harness);
      const snapshot = await history.readSessionHarness();
      if (!snapshot?.module?.trim()) fail(409, 'No saved conversation snapshot is available.');
      if (snapshot?.workIdentity?.hash && snapshot.workIdentity.hash !== initial.spec.hash) fail(409, 'Saved snapshot does not match the current deployment.');
      const previous = sessions.get(id);
      if (previous) { await previous.close(true); sessions.delete(id); archived.set(id, saved); }
      const registry = await fs.readFile(path.join(directory(id), 'processes.json'), 'utf8').then(text => JSON.parse(text) as { v: number; processes: ManagedProcess[] }).catch(() => undefined);
      if ((!registry || registry.v !== 1 || !Array.isArray(registry.processes)) && saved.managedProcesses.length) fail(409, 'Saved process metadata is missing or corrupt. Conversation history is preserved; repair the process registry or start a new agent conversation.');
      const processes = registry?.v === 1 && Array.isArray(registry.processes) ? registry.processes : [];
      const lost = processes.filter(process => process.state === 'interrupted').map(process => ({ id: process.id, name: process.name, reason: process.attempt.reason }));
      saved.continuation = { at: new Date().toISOString(), notice: `Conversation memory restored. ${lost.length} previous managed process attempt(s) are no longer running and were NOT restarted. Old input/forms and suspended continuations are not restored.`, lostProcesses: lost };
      const session = await newSession(undefined, undefined, { view: saved, processes, messages: snapshot!.memory?.agent });
      archived.delete(id); event('session_continued', saved.continuation, id); await journal.flush(); return session.publicView();
    })();
    continuing.set(id, job);
    try { return await job; } finally { continuing.delete(id); }
  }
  async function trace(id: string, processId?: string) {
    const session = sessions.get(identifier(id));
    const name = processId ? `trace-${identifier(processId)}.json` : 'trace.json';
    if (session && session.view.state === 'ready' && (!processId || session.ownsProcess(processId))) {
      try {
        const entries = await session.call(processId ? 'processTrace' : 'trace', processId ? session.managedProcess(processId).attempt.pid : undefined, 3000) as unknown[];
        if (!entries.length) {
          const saved = await fs.readFile(path.join(directory(id), name), 'utf8').then(text => JSON.parse(text) as { entries?: unknown[] }).catch(() => undefined);
          if (saved?.entries?.length) return { ...saved, partial: true, note: 'Last saved capture; this runtime has no retained trace yet.' };
        }
        const result = { entries, capture: 'enabled', partial: Boolean(session.view.operation || session.view.processes.some(item => !['done', 'killed', 'crashed', 'interrupted'].includes(item.state))), truncated: entries.length >= 10000, snapshot: session.spec.hash, at: new Date().toISOString() };
        await atomicJson(path.join(directory(id), name), journal.sanitize(result)); return result;
      } catch (error) {
        const cached = await fs.readFile(path.join(directory(id), name), 'utf8').then(text => JSON.parse(text) as object).catch(() => undefined);
        if (cached) return { ...cached, partial: true, note: 'Last available capture; the runtime could not answer now.' };
        fail(409, String(error));
      }
    }
    view(id);
    return fs.readFile(path.join(directory(id), name), 'utf8').then(text => JSON.parse(text)).catch(() => ({ entries: [], capture: 'unavailable', partial: true, note: 'No saved trace capture.' }));
  }
  function startDiagram(body: Record<string, unknown>, id?: string) {
    const shell = initial.spec.shell!;
    if (id) view(id);
    if (typeof body.entry !== 'string' || ![...shell.workflows, ...shell.tools].some(item => item.goal === body.entry)) fail(400, 'Select a declared workflow or tool');
    if (body.mode !== undefined && !['presentation', 'spec'].includes(String(body.mode))) fail(400, 'Invalid diagram mode');
    const key = `${initial.spec.hash}:${body.entry}:${body.mode ?? 'presentation'}`;
    if (diagramCache.has(key)) return { status: 200, value: { cached: true, diagram: diagramCache.get(key) } };
    if (diagram) fail(409, 'A diagram is already being generated');
    const job = { id: randomUUID(), sessionId: id, cancelled: false, runtime: undefined as LiveSession | undefined }; diagram = job;
    event('diagram_started', { entry: body.entry }, id, job.id);
    diagramTask = (async () => {
      try {
        job.runtime = new LiveSession({ ...runtimeOptions, transient: true, tools: [], snapshot: initial.spec.snapshot, source: undefined }, journal);
        await job.runtime.open(); if (job.cancelled) return;
        const result = await job.runtime.call('diagram', body, 120000);
        if (!job.cancelled) {
          if (Buffer.byteLength(JSON.stringify(result)) > 4 * 1024 * 1024) throw new Error('Diagram artifact exceeds 4 MiB');
          const artifactId = `d_${randomUUID().replace(/-/g, '')}`;
          await atomicJson(path.join(stateDir, 'diagrams', artifactId + '.json'), journal.sanitize(result, 4 * 1024 * 1024));
          const reference = { artifactId, entry: body.entry, mode: body.mode ?? 'presentation', snapshot: initial.spec.hash };
          if (diagramCache.size >= 100) diagramCache.delete(diagramCache.keys().next().value!);
          diagramCache.set(key, reference); event('diagram_finished', reference, id, job.id);
        }
      } catch (error) { if (!job.cancelled) event('diagram_failed', { error: String(error) }, id, job.id); }
      finally {
        try {
          const usage = job.runtime?.view.usage;
          // Continuation and archived usage writes must not overwrite one another.
          if (id) await continuing.get(id)?.catch(() => undefined);
          const owner = id ? sessions.get(id) : undefined;
          if (usage && owner) await owner.recordUsage(usage, 'diagram', job.id);
          else if (usage) {
            const saved = id ? archived.get(id) : undefined;
            if (saved) { saved.usage.inputTokens += usage.inputTokens; saved.usage.outputTokens += usage.outputTokens; }
            event('usage', { usage, source: 'diagram', totals: saved?.usage }, id, job.id);
            if (id && saved) {
              const write = atomicJson(path.join(directory(id), 'session.json'), journal.sanitize(saved)); archivedWrites.set(id, write);
              try { await write; } finally { if (archivedWrites.get(id) === write) archivedWrites.delete(id); }
            }
          }
        } finally {
          try {
            await job.runtime?.close();
            if (job.runtime) await fs.rm(path.join(stateDir, 'sessions', job.runtime.id), { recursive: true, force: true });
          } finally { if (diagram === job) diagram = undefined; }
        }
      }
    })().catch(error => options.onDiagnostic?.(`Diagram cleanup failed: ${String(error)}`));
    return { status: 202, value: { operationId: job.id } };
  }
  function close(): Promise<void> {
    return shutdownPromise ??= shutdown();
  }
  async function shutdown() {
    closing = true;
    if (diagram) { diagram.cancelled = true; await diagram.runtime?.close().catch(error => options.onDiagnostic?.(String(error))); }
    await diagramTask.catch(error => options.onDiagnostic?.(String(error)));
    for (const session of sessions.values()) {
      if (session.view.state === 'ready') await trace(session.id).catch(() => undefined);
      await session.close().catch(error => options.onDiagnostic?.(String(error)));
    }
    for (const stream of streams) stream.end();
    await new Promise<void>(resolve => {
      if (server?.listening) { server.close(() => resolve()); server.closeAllConnections(); }
      else resolve();
    });
    await journal.close(); await lock.close(); await fs.rm(lockFile, { force: true });
  }
  try {
    await journal.open();
    await fs.writeFile(path.join(stateDir, '.gitignore'), '*\n', { flag: 'wx', mode: 0o600 }).catch(error => {
      if ((error as NodeJS.ErrnoException).code !== 'EEXIST') throw error;
    });
    await privateDirectory(workspace, path.relative(workspace, path.join(stateDir, 'diagrams')));
    // Historical sessions are visible but never silently restarted.
    for (const entry of await fs.readdir(path.join(stateDir, 'sessions'), { withFileTypes: true }).catch(() => [])) {
      if (!entry.isDirectory() || !/^s_[A-Za-z0-9-]+$/.test(entry.name)) continue;
      const saved = await fs.readFile(path.join(directory(entry.name), 'session.json'), 'utf8').then(text => JSON.parse(text) as SessionView).catch(() => undefined);
      if (!saved) continue;
      saved.id = entry.name;
      if (!saved.kind) {
        const history = new HistoryStore(workspace, saved.id, { dir: path.relative(workspace, path.join(directory(saved.id), 'history')) }, saved.harness);
        const metadata = await history.readSessionMetadata();
        if (metadata?.shellKind === 'workflow' || metadata?.kind === 'workflow-run') {
          const last = (await history.readTurns()).filter(turn => turn.workflow).at(-1);
          saved.kind = 'workflow'; saved.title = last?.workflow?.name ?? 'Saved workflows'; saved.titleSource = 'workflow';
          saved.workflow = { name: saved.title, inputs: last?.workflow?.inputs, status: last?.workflow?.status ?? (last ? ({ failed: 'failed', aborted: 'cancelled', suspended: 'suspended', running: 'interrupted' } as Record<string, string>)[last.outcome] ?? 'succeeded' : 'history'), legacy: true };
        } else saved.kind = 'agent';
      }
      saved.titleSource ??= /^New session$|^Work session$|^New agent conversation$/.test(saved.title) ? 'default' : 'user';
      if (saved.workflow && ['pending', 'running', 'suspended'].includes(saved.workflow.status)) { saved.workflow.status = 'interrupted'; saved.workflow.finishedAt = new Date().toISOString(); }
      saved.operation = undefined; saved.inputs = []; saved.forms = []; saved.suspended = false; saved.naming = 'idle';
      if (saved.state !== 'closed') saved.state = 'interrupted';
      saved.processes = (saved.processes ?? []).map(info => ({ ...info, state: ['done', 'crashed', 'killed'].includes(info.state) ? info.state : 'interrupted' }));
      saved.managedProcesses = (saved.managedProcesses ?? []).map(process => ({ ...process, state: ['done', 'crashed', 'killed'].includes(process.state) ? process.state : 'interrupted' }));
      const registryFile = path.join(directory(entry.name), 'processes.json');
      const registry = await fs.readFile(registryFile, 'utf8').then(text => JSON.parse(text) as { v: number; processes: ManagedProcess[] }).catch(() => undefined);
      if (registry?.v === 1 && Array.isArray(registry.processes)) {
        for (const process of registry.processes) if (!['done', 'crashed', 'killed', 'interrupted'].includes(process.state)) {
          process.state = 'interrupted'; process.attempt.finishedAt ??= new Date().toISOString();
          process.attempt.reason ??= 'Server restarted; process was not resumed';
        }
        saved.managedProcesses = registry.processes.map(({ launch: _launch, ...process }) => process);
        await atomicJson(registryFile, registry);
      }
      archived.set(entry.name, saved);
    }
    const harness = options.harness ?? (options.file ? path.basename(options.file, path.extname(options.file)).toLowerCase().replace(/[^a-z0-9_]/g, '_').replace(/^[^a-z]/, 'h_') : 'main');
    assertHarnessName(harness);
    let source: string;
    if (options.file) {
      const file = await fs.realpath(path.resolve(workspace, options.file));
      const relative = path.relative(workspace, file);
      if (relative === '..' || relative.startsWith('..' + path.sep) || path.isAbsolute(relative) || path.extname(file) !== '.dml') throw new Error('Harness must be a .dml file inside the workspace');
      source = await fs.readFile(file, 'utf8');
      if (Buffer.byteLength(source) > 2 * 1024 * 1024) throw new Error('Harness exceeds 2 MiB');
    } else {
      source = await readNamedHarness(workspace, harness);
    }
    runtimeOptions = { ...options, workspace, stateDir, harness, source, backend, tools: options.tools ?? ['bash'] };
    // Validate once without publishing a misleading blank workflow session.
    initial = new LiveSession({ ...runtimeOptions, transient: true }, journal); sessions.set(initial.id, initial);
    await initial.open();
    runtimeOptions = { ...runtimeOptions, source: undefined, snapshot: initial.spec.snapshot };
    const shell = initial.spec.shell!;
    if (shell.kind === 'agent') await initial.publishAgent();
    else { await initial.close(); sessions.delete(initial.id); await fs.rm(directory(initial.id), { recursive: true, force: true }); }
    const publicSpec = { harness, hash: initial.spec.hash, version: initial.spec.version, model: options.model, provider: options.provider,
      shell: { kind: shell.kind, welcome: shell.welcome, workflows: shell.workflows, tools: shell.tools, hostTools: shell.hostTools },
      capabilities: { tools: runtimeOptions.tools, sandbox: initial.executionEnvironment?.sandboxed ?? false, executionBackend: initial.executionEnvironment?.kind, trustedUsersOnly: true },
    };
    server = http.createServer((request, response) => {
      void handle(request, response).catch(error => {
        if (response.headersSent) { response.end(); return; }
        const status = error instanceof HttpError ? error.status : 500;
        response.writeHead(status, { 'content-type': 'application/json', 'cache-control': 'no-store' });
        response.end(JSON.stringify({ error: status === 500 ? 'Server operation failed' : error.message }));
        if (status === 500) options.onDiagnostic?.(String(error));
      });
    });
    server.headersTimeout = 15000; server.requestTimeout = 30000;
    async function handle(request: http.IncomingMessage, response: http.ServerResponse) {
      response.setHeader('x-content-type-options', 'nosniff');
      response.setHeader('referrer-policy', 'no-referrer');
      response.setHeader('content-security-policy', "default-src 'self'; script-src 'self'; style-src 'self'; img-src 'self' blob: data:; connect-src 'self'; frame-src 'none'; object-src 'none'; base-uri 'none'; frame-ancestors 'none'");
      const authority = request.headers.host;
      if (!authority || authority !== new URL(publicOrigin).host) fail(403, 'Unexpected Host');
      if (request.headers.origin && request.headers.origin !== publicOrigin) fail(403, 'Unexpected Origin');
      const url = new URL(request.url ?? '/', publicOrigin);
      const route = url.pathname.split('/').filter(Boolean).map(decodeURIComponent);
      const method = request.method;
      if (route[0] !== 'api') {
        if (method !== 'GET' && method !== 'HEAD') fail(405, 'Method not allowed');
        const assets: Record<string, [string, string]> = {
          '/api-docs': ['api-docs.html', 'text/html'], '/api-docs.js': ['api-docs.js', 'text/javascript'],
          '/': ['index.html', 'text/html'], '/app.js': ['app.js', 'text/javascript'],
          '/icons.js': ['icons.js', 'text/javascript'], '/markdown.js': ['markdown.js', 'text/javascript'],
          '/marked.js': ['marked.js', 'text/javascript'], '/purify.js': ['purify.js', 'text/javascript'],
          '/style.css': ['style.css', 'text/css'], '/web.css': ['web.css', 'text/css'], '/web-work.css': ['web-work.css', 'text/css'],
          '/deepclause-logo.png': ['deepclause-logo.png', 'image/png'], '/deepclause-mark.svg': ['deepclause-mark.svg', 'image/svg+xml'],
          '/manrope-latin.woff2': ['manrope-latin.woff2', 'font/woff2'], '/ibm-plex-mono-latin.woff2': ['ibm-plex-mono-latin.woff2', 'font/woff2'],
        };
        const asset = assets[url.pathname]; if (!asset) fail(404, 'Not found');
        response.writeHead(200, { 'content-type': `${asset[1]}; charset=utf-8`, 'cache-control': 'no-cache' });
        response.end(method === 'HEAD' ? undefined : await fs.readFile(new URL(`./ui/${asset[0]}`, import.meta.url))); return;
      }
      const authorization = request.headers.authorization;
      const supplied = Buffer.from(authorization?.startsWith('Bearer ') ? authorization.slice(7) : '');
      const expected = Buffer.from(token);
      if (supplied.length !== expected.length || !timingSafeEqual(supplied, expected)) fail(401, 'A valid bearer token is required');
      if (closing) fail(503, 'Server is shutting down');
      const send = (value: unknown, status = 200) => { response.writeHead(status, { 'content-type': 'application/json', 'cache-control': 'no-store' }); response.end(JSON.stringify(journal.sanitize(value))); };
      if (route[1] === 'harness' && route.length === 2 && method === 'GET') { send({ ...publicSpec, persistenceAvailable: journal.persistenceAvailable, diagnostics }); return; }
      if (route[1] === 'docs' && route.length === 2 && method === 'GET') { send(buildApiDocumentation(publicSpec, publicOrigin)); return; }
      if (route[1] === 'openapi.json' && route.length === 2 && method === 'GET') { send(buildApiDocumentation(publicSpec, publicOrigin).openapi); return; }
      if (route[1] === 'workflows' && route.length === 4 && route[3] === 'runs' && method === 'POST') {
        const body = await jsonBody(request); const entry = shell.workflows.find(flow => flow.name === route[2]);
        if (!entry) fail(404, 'Unknown workflow');
        if (!body.inputs || typeof body.inputs !== 'object' || Array.isArray(body.inputs)) fail(400, 'inputs must be an object');
        try { workInvocation(entry!, body.inputs as Record<string, unknown>); } catch (error) { fail(400, String(error)); }
        const session = await newSession(undefined, entry!.name);
        const operationId = session.startOperation({ kind: 'workflow', name: entry!.name, inputs: body.inputs as Record<string, unknown> });
        send({ session: session.publicView(), sessionId: session.id, operationId }, 202); return;
      }
      if (route[1] === 'events' && method === 'GET') {
        const after = numberParam(url.searchParams.get('after'), 0);
        if (route[2] === 'history') {
          send({ events: await journal.history(after, Math.max(1, numberParam(url.searchParams.get('limit'), 500, 1000)), url.searchParams.get('sessionId') ?? undefined, url.searchParams.get('processId') ?? undefined), head: journal.sequence }); return;
        }
        if (route.length !== 2) fail(404, 'Not found');
        const cursor = numberParam(request.headers['last-event-id'] as string | null ?? url.searchParams.get('after'), after);
        response.writeHead(200, { 'content-type': 'text/event-stream', 'cache-control': 'no-cache, no-transform', connection: 'keep-alive', 'x-accel-buffering': 'no' });
        response.flushHeaders(); streams.add(response);
        const write = (record: EventRecord) => { if (!response.destroyed) { response.write(`id: ${record.seq}\ndata: ${JSON.stringify(record)}\n\n`); if (response.writableLength > 1024 * 1024) response.destroy(); } };
        let replaying = true; const queued: EventRecord[] = [];
        const unsubscribe = journal.subscribe(record => { if (replaying) { queued.push(record); if (queued.length > 2000) response.destroy(); } else write(record); });
        const heartbeat = setInterval(() => { if (!response.destroyed) response.write(': heartbeat\n\n'); }, 15000);
        response.on('close', () => { clearInterval(heartbeat); unsubscribe(); streams.delete(response); });
        const head = journal.sequence;
        const recent = journal.recent;
        if (cursor > head) response.write(`event: reset\ndata: {"reason":"cursor_ahead"}\n\n`);
        else if (recent.length && cursor >= recent[0].seq - 1) { for (const record of recent) if (record.seq > cursor && record.seq <= head) write(record); }
        else {
          const records = await journal.history(cursor, 1000);
          if (records.length === 1000 && records[records.length - 1].seq < head) response.write(`event: reset\ndata: {"reason":"history_required","head":${head}}\n\n`);
          else for (const record of records) if (record.seq <= head) write(record);
        }
        replaying = false; for (const record of queued) if (record.seq > head) write(record);
        if (response.destroyed) { clearInterval(heartbeat); unsubscribe(); streams.delete(response); }
        return;
      }
      if (route[1] === 'diagrams' && route.length === 2 && method === 'POST') {
        const body = await jsonBody(request); const result = startDiagram(body, typeof body.sessionId === 'string' ? identifier(body.sessionId) : undefined); send(result.value, result.status); return;
      }
      if (route[1] === 'diagrams' && route[2] === 'jobs' && route[3] && route[4] === 'cancel' && method === 'POST') {
        await jsonBody(request); if (!diagram || diagram.id !== route[3]) fail(404, 'Diagram job not found');
        const job = diagram!; job.cancelled = true; await job.runtime?.close(); event('diagram_failed', { error: 'Cancelled' }, job.sessionId, route[3]); send({ ok: true }); return;
      }
      if (route[1] === 'diagrams' && route.length === 3 && method === 'GET') {
        const artifactId = identifier(route[2]);
        const text = await fs.readFile(path.join(stateDir, 'diagrams', artifactId + '.json'), 'utf8').catch(() => fail(404, 'Diagram artifact not found'));
        response.writeHead(200, { 'content-type': 'application/json', 'cache-control': 'no-store' });
        response.end(JSON.stringify(journal.sanitize(JSON.parse(text), 4 * 1024 * 1024))); return;
      }
      if (route[1] !== 'sessions') fail(404, 'Not found');
      if (route.length === 2) {
        if (method === 'GET') { send({ sessions: [...[...archived.values()].filter(item => !sessions.has(item.id)), ...[...sessions.values()].map(item => item.publicView())], cursor: journal.sequence }); return; }
        if (method === 'POST') { const body = await jsonBody(request); if (body.kind !== undefined && body.kind !== 'agent') fail(400, 'POST /api/sessions starts an agent conversation; use /api/workflows/{name}/runs for workflow execution.'); if (body.title !== undefined && typeof body.title !== 'string') fail(400, 'title must be a string'); const session = await newSession(typeof body.title === 'string' ? body.title : undefined); send(session.publicView(), 201); return; }
      }
      const id = identifier(route[2] ?? '');
      if (route.length === 3) {
        if (method === 'GET') { send(view(id)); return; }
        if (method === 'PATCH') { if (view(id).kind === 'workflow') fail(409, 'Workflow execution sessions keep their workflow name'); const body = await jsonBody(request); if (typeof body.title !== 'string') fail(400, 'title must be a string'); await live(id).rename(String(body.title)); send(view(id)); return; }
        if (method === 'DELETE') {
          const session = live(id);
          if (diagram?.sessionId === id) { diagram.cancelled = true; await diagram.runtime?.close(); await diagramTask; }
          if (session.view.state === 'ready') await trace(id).catch(() => undefined);
          await session.close(); archived.set(id, session.publicView()); sessions.delete(id); send(view(id)); return;
        }
      }
      if (route[3] === 'continue' && route.length === 4 && method === 'POST') { await jsonBody(request); send(await continueAgent(id)); return; }
      if (route[3] === 'trace' && method === 'GET') { send(await trace(id)); return; }
      if (route[3] === 'operations' && route.length === 4 && method === 'POST') {
        const body = await jsonBody(request);
        let op: Operation;
        if (body.kind === 'chat' && typeof body.text === 'string' && body.text.trim() && body.text.length <= 50000) op = { kind: 'chat', text: body.text };
        else if (body.kind === 'workflow' && typeof body.name === 'string' && body.inputs && typeof body.inputs === 'object' && !Array.isArray(body.inputs)) op = { kind: 'workflow', name: body.name, inputs: body.inputs as Record<string, unknown> };
        else if (body.kind === 'resume') op = { kind: 'resume' };
        else fail(400, 'Invalid Work operation');
        if (op!.kind === 'chat' && view(id).state !== 'ready') await continueAgent(id);
        try { send({ operationId: live(id).startOperation(op!) }, 202); } catch (error) { fail(409, String(error)); } return;
      }
      if (route[3] === 'cancel' && method === 'POST') {
        const body = await jsonBody(request);
        try { await live(id).cancel(String(body.operationId)); } catch (error) { fail(409, String(error)); }
        send({ ok: true }); return;
      }
      if (route[3] === 'inputs' && route[4] && method === 'POST') {
        const body = await jsonBody(request); if (body.answer !== undefined && typeof body.answer !== 'string') fail(400, 'answer must be a string');
        try { await live(id).call('input', { inputId: identifier(route[4]), answer: body.answer }); } catch (error) { fail(409, String(error)); } send({ ok: true }); return;
      }
      if (route[3] === 'forms' && route[4] && method === 'POST') {
        const change = await jsonBody(request);
        if (typeof change.action !== 'string' || !Number.isSafeInteger(change.revision) || !change.values || typeof change.values !== 'object' || Array.isArray(change.values)) fail(400, 'Invalid form action/revision/values');
        if (route[4].length > 200 || /[\x00-\x1f]/.test(route[4])) fail(400, 'Invalid form identifier');
        try { await live(id).call('form', { formId: route[4], change }); } catch (error) { fail(409, String(error)); } send({ ok: true }); return;
      }
      if (route[3] === 'processes') {
        if (route.length === 4 && method === 'GET') { send(view(id).processes); return; }
        const processId = identifier(route[4] ?? '');
        if (!view(id).managedProcesses.some(item => item.id === processId)) fail(404, 'Unknown process in this session');
        if (route[5] === 'logs' && method === 'GET') { view(id); send({ events: await journal.history(numberParam(url.searchParams.get('after'), 0), 500, id, processId), head: journal.sequence }); return; }
        if (route[5] === 'trace' && method === 'GET') { send(await trace(id, processId)); return; }
        if (route[5] === 'stop' && method === 'POST') { await jsonBody(request); await live(id).stopProcess(processId); send({ ok: true }); return; }
      }
      if (route[3] === 'diagrams' && route.length === 4 && method === 'POST') {
        const result = startDiagram(await jsonBody(request), id); send(result.value, result.status); return;
      }
      if (route[3] === 'diagrams' && route[4] && route[5] === 'cancel' && method === 'POST') {
        await jsonBody(request); if (!diagram || diagram.id !== route[4] || diagram.sessionId !== id) fail(404, 'Diagram job not found');
        diagram!.cancelled = true; await diagram!.runtime?.close(); event('diagram_failed', { error: 'Cancelled' }, id, route[4]); send({ ok: true }); return;
      }
      fail(404, 'Not found');
    }
    await new Promise<void>((resolve, reject) => { server!.once('error', reject); server!.listen(options.port ?? 8080, host, resolve); });
    const address = server.address();
    if (!address || typeof address === 'string') throw new Error('No TCP listening address');
    publicOrigin = options.publicUrl ? new URL(options.publicUrl).origin : `http://${host.includes(':') ? `[${host}]` : host}:${address.port}`;
    return { url: publicOrigin, token, stateDir, journal, sessions, close, address, capabilities: publicSpec.capabilities };
  } catch (error) { await close(); throw error; }
}
