import * as http from 'node:http';
import { randomBytes, timingSafeEqual } from 'node:crypto';
import type { Socket } from 'node:net';

export interface AppPreview { port: number; origin: string }
interface Entry extends AppPreview {
  server: http.Server;
  secret: string;
  cookie: string;
  launches: Map<string, number>;
  sockets: Set<Socket>;
  requests: Set<http.ClientRequest>;
}
const equal = (a: string, b: string) => {
  const x = Buffer.from(a), y = Buffer.from(b);
  return x.length === y.length && timingSafeEqual(x, y);
};
export function appPort(value: unknown): number {
  if (typeof value !== 'number' || !Number.isSafeInteger(value) || value < 1024 || value > 65535) throw new Error('App port must be an integer in 1024..65535');
  return value;
}

/** Session-owned, ephemeral HTTP previews. Never proxy arbitrary URLs or place
 * executable app HTML on the authenticated Work origin. No restored forwards. */
export class AppPreviews {
  private entries = new Map<number, Entry>();
  private queue: Promise<unknown> = Promise.resolve();
  private stopped = false;
  private generation = 0;
  constructor(private readonly options: {
    parentOrigin: () => string;
    forward: (port: number, signal?: AbortSignal) => Promise<number>;
    unforward: (port: number) => void;
    changed?: () => void;
    /**
     * Hostname written into preview origins. Loopback by default (the safest
     * mode). A public deployment names the address browsers already use, so
     * each app keeps its own origin instead of sharing the Work origin.
     */
    hostname?: string;
    /** Address the preview proxy listens on. Loopback unless public mode says otherwise. */
    bind?: string;
  }) {}
  list(): AppPreview[] { return [...this.entries.values()].map(({ port, origin }) => ({ port, origin })); }
  open(value: unknown, signal?: AbortSignal): Promise<AppPreview> {
    const port = appPort(value);
    const job = this.queue.then(async () => {
      if (this.stopped || signal?.aborted) throw new Error('App previews are closed or cancelled');
      const old = this.entries.get(port); if (old) return { port, origin: old.origin };
      if (this.entries.size >= 3) throw new Error('At most three app previews per session');
      const parent = new URL(this.options.parentOrigin());
      if (parent.protocol !== 'http:') throw new Error('App previews require an HTTP Work origin');
      // One origin per app: no shared origin with the authenticated Work UI, so
      // sandboxed app code cannot reach the UI's token or API. The default stays
      // loopback; `--preview-host` makes the same origins reachable remotely.
      const loopback = ['127.0.0.1', 'localhost', '::1'].includes(parent.hostname);
      const ipv6 = parent.hostname === '::1' || parent.hostname === '[::1]';
      const hostname = this.options.hostname ?? (ipv6 ? '[::1]' : '127.0.0.1');
      const bind = this.options.bind ?? (ipv6 ? '::1' : '127.0.0.1');
      if (!hostname || /[\s/]/.test(hostname)) throw new Error('Invalid app preview hostname');
      if (loopback && !['127.0.0.1', 'localhost', '::1', '[::1]'].includes(hostname)) throw new Error('App preview hostname must stay loopback for a loopback Work origin');
      const generation = this.generation;
      const target = await this.options.forward(port, signal);
      if (this.stopped || signal?.aborted || generation !== this.generation) { this.options.unforward(port); throw new Error('App previews are closed or the VM was reset'); }
      const server = http.createServer();
      const entry: Entry = { port, origin: '', server, secret: randomBytes(32).toString('base64url'),
        cookie: 'dc_app_' + randomBytes(12).toString('hex'), launches: new Map(), sockets: new Set(), requests: new Set() };
      server.on('request', (request, response) => this.handle(entry, target, parent.origin, request, response));
      server.on('connection', socket => { entry.sockets.add(socket); socket.on('close', () => entry.sockets.delete(socket)); });
      server.on('upgrade', (_request, socket) => socket.end('HTTP/1.1 426 Upgrade Required\r\nConnection: close\r\n\r\nWebSocket previews are not supported.'));
      server.requestTimeout = 30000; server.headersTimeout = 15000;
      try {
        await new Promise<void>((resolve, reject) => { server.once('error', reject); server.listen(0, bind, resolve); });
        const address = server.address(); if (!address || typeof address === 'string') throw new Error('No preview address');
        entry.origin = `http://${hostname}:${address.port}`;
        if (this.stopped || signal?.aborted || generation !== this.generation) throw new Error('App previews are closed or the VM was reset');
        this.entries.set(port, entry); this.options.changed?.();
        return { port, origin: entry.origin };
      } catch (error) { this.destroy(entry); throw error; }
    });
    this.queue = job.catch(() => {}); return job;
  }
  launch(value: unknown): { url: string } {
    const entry = this.entries.get(appPort(value)); if (!entry || this.stopped) throw new Error('No live app preview');
    const now = Date.now(); for (const [key, until] of entry.launches) if (until < now) entry.launches.delete(key);
    if (entry.launches.size >= 16) throw new Error('Too many outstanding preview launches');
    const key = randomBytes(32).toString('base64url'); entry.launches.set(key, now + 60000);
    return { url: `${entry.origin}/__dc_launch/${key}` };
  }
  close(value: unknown): Promise<void> {
    const port = appPort(value);
    const job = this.queue.then(() => {
      const entry = this.entries.get(port);
      if (entry) { this.entries.delete(port); this.destroy(entry); this.options.changed?.(); }
    });
    this.queue = job.catch(() => {}); return job;
  }
  /** VM resets revoke previews immediately; a later explicit open can start anew. */
  reset(): void { this.generation++; for (const entry of this.entries.values()) this.destroy(entry); this.entries.clear(); this.options.changed?.(); }
  async dispose(): Promise<void> { this.stopped = true; this.reset(); await this.queue; this.reset(); }
  private destroy(entry: Entry): void {
    entry.launches.clear(); for (const request of entry.requests) request.destroy();
    for (const socket of entry.sockets) socket.destroy(); entry.server.close(); this.options.unforward(entry.port);
  }
  private handle(entry: Entry, target: number, parent: string, request: http.IncomingMessage, response: http.ServerResponse): void {
    const reject = (status: number, text: string) => { response.writeHead(status, { 'content-type': 'text/plain; charset=utf-8', 'cache-control': 'no-store', 'referrer-policy': 'no-referrer', 'x-content-type-options': 'nosniff', 'content-security-policy': "default-src 'none'; frame-ancestors 'none'" }); response.end(text); };
    if (this.stopped || this.entries.get(entry.port) !== entry) { reject(410, 'Preview closed'); return; }
    if (request.headers.host !== new URL(entry.origin).host) { reject(403, 'Unexpected Host'); return; }
    let url: URL; try { url = new URL(request.url ?? '/', entry.origin); } catch { reject(400, 'Invalid URL'); return; }
    if (url.origin !== entry.origin || request.url?.startsWith('//')) { reject(400, 'Invalid URL'); return; }
    if (url.pathname.startsWith('/__dc_launch/')) {
      const key = url.pathname.slice('/__dc_launch/'.length), until = entry.launches.get(key);
      if (request.method !== 'GET' || !until || until < Date.now() || (request.headers.origin && request.headers.origin !== parent)) { reject(403, 'Invalid or expired launch'); return; }
      entry.launches.delete(key);
      response.writeHead(303, { location: '/', 'cache-control': 'no-store', 'referrer-policy': 'no-referrer',
        'set-cookie': `${entry.cookie}=${entry.secret}; HttpOnly; SameSite=Strict; Path=/` }); response.end(); return;
    }
    const cookie = (request.headers.cookie ?? '').split(';').map(part => part.trim()).find(part => part.startsWith(entry.cookie + '='))?.slice(entry.cookie.length + 1) ?? '';
    if (!equal(cookie, entry.secret)) { reject(401, 'Open this app from the Work Apps panel'); return; }
    if (request.headers.origin && request.headers.origin !== entry.origin) { reject(403, 'Unexpected Origin'); return; }
    if (request.headers['sec-fetch-site'] === 'cross-site') { reject(403, 'Cross-site preview request'); return; }
    if (!['GET', 'HEAD', 'POST', 'PUT', 'PATCH', 'DELETE', 'OPTIONS'].includes(request.method ?? '')) { reject(405, 'Method not allowed'); return; }
    if (Number(request.headers['content-length'] ?? 0) > 1024 * 1024) { reject(413, 'Preview request exceeds 1 MiB'); return; }
    const headers: http.OutgoingHttpHeaders = { host: `127.0.0.1:${entry.port}`, connection: 'close' };
    for (const key of ['accept', 'accept-language', 'content-type', 'content-length', 'range', 'if-none-match', 'if-modified-since']) if (request.headers[key] !== undefined) headers[key] = request.headers[key];
    if (request.headers.origin) headers.origin = `http://127.0.0.1:${entry.port}`;
    let replied = false;
    const upstream = http.request({ host: '127.0.0.1', port: target, method: request.method, path: url.pathname + url.search, headers }, incoming => {
      const output: http.OutgoingHttpHeaders = { 'cache-control': 'no-store', 'referrer-policy': 'no-referrer', 'x-content-type-options': 'nosniff',
        'content-security-policy': `sandbox allow-scripts allow-same-origin allow-forms; default-src 'self' data: blob:; script-src 'self' 'unsafe-inline' 'unsafe-eval'; style-src 'self' 'unsafe-inline'; connect-src 'self'; worker-src 'none'; frame-src 'none'; object-src 'none'; base-uri 'self'; form-action 'self'; frame-ancestors ${parent}` };
      for (const key of ['content-type', 'content-length', 'content-encoding', 'etag', 'last-modified', 'accept-ranges', 'content-range']) if (incoming.headers[key] !== undefined) output[key] = incoming.headers[key];
      if (incoming.headers.location) {
        let destination: URL;
        try { destination = new URL(incoming.headers.location, `http://127.0.0.1:${entry.port}${url.pathname}`); }
        catch { incoming.destroy(); reject(502, 'Invalid app redirect'); replied = true; return; }
        if (destination.protocol !== 'http:' || !['127.0.0.1', 'localhost', '192.168.127.3'].includes(destination.hostname) || destination.port !== String(entry.port) || destination.username || destination.password || destination.pathname.startsWith('//')) { incoming.destroy(); reject(502, 'External app redirects are blocked'); replied = true; return; }
        output.location = destination.pathname + destination.search + destination.hash;
      }
      replied = true; response.writeHead(incoming.statusCode ?? 502, output);
      let size = 0; incoming.on('data', chunk => { size += chunk.length; if (size > 16 * 1024 * 1024) { incoming.destroy(); response.destroy(); } });
      incoming.on('error', () => response.destroy()); incoming.pipe(response);
    });
    entry.requests.add(upstream); upstream.on('close', () => entry.requests.delete(upstream));
    upstream.setTimeout(30000, () => upstream.destroy(new Error('Preview timed out')));
    upstream.on('error', () => { if (!replied && !response.headersSent) reject(502, 'App unavailable; start an HTTP server on 0.0.0.0 in the VM'); else response.destroy(); });
    let size = 0; request.on('data', chunk => { size += chunk.length; if (size > 1024 * 1024) { upstream.destroy(); if (!response.headersSent) reject(413, 'Preview request exceeds 1 MiB'); else response.destroy(); } });
    request.on('aborted', () => upstream.destroy()); response.on('close', () => { if (!response.writableEnded) upstream.destroy(); });
    request.pipe(upstream);
  }
}
