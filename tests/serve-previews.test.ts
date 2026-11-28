import { afterEach, describe, expect, it, vi } from 'vitest';
import * as http from 'node:http';
import type { AddressInfo } from 'node:net';
import { AppPreviews, appPort } from '../src/serve/previews.js';
import { createReplToolset } from '../src/repl/toolset.js';

const cleanups: Array<() => unknown> = [];
afterEach(async () => { for (const close of cleanups.splice(0).reverse()) await close(); });
async function fixture() {
  const seen: http.IncomingHttpHeaders[] = [];
  const app = http.createServer((request, response) => {
    seen.push(request.headers);
    if (request.url === '/redirect') { response.writeHead(302, { location: '/asset.js' }); response.end(); return; }
    if (request.url === '/escape') { response.writeHead(302, { location: 'http://example.com/' }); response.end(); return; }
    if (request.url === '/bad-redirect') { response.writeHead(302, { location: 'http://[' }); response.end(); return; }
    response.setHeader('set-cookie', 'stolen=value');
    response.setHeader('access-control-allow-origin', '*');
    response.setHeader('content-type', request.url === '/asset.js' ? 'text/javascript' : 'text/html');
    response.end(request.url === '/asset.js' ? 'document.body.dataset.ready="yes";' : '<h1>Guest app</h1><script src="/asset.js"></script>');
  });
  await new Promise<void>(resolve => app.listen(0, '127.0.0.1', resolve));
  cleanups.push(() => new Promise<void>(resolve => { app.closeAllConnections(); app.close(() => resolve()); }));
  const forward = vi.fn(async () => (app.address() as AddressInfo).port), unforward = vi.fn();
  const previews = new AppPreviews({ parentOrigin: () => 'http://127.0.0.1:8080', forward, unforward });
  cleanups.push(() => previews.dispose());
  return { previews, seen, forward, unforward };
}
async function login(previews: AppPreviews, port = 3000) {
  const app = await previews.open(port), launch = previews.launch(port);
  const response = await fetch(launch.url, { redirect: 'manual' });
  expect(response.status).toBe(303);
  return { ...app, launch, cookie: response.headers.get('set-cookie')!.split(';')[0] };
}
function raw(origin: string, path: string, headers: http.OutgoingHttpHeaders): Promise<number> {
  return new Promise((resolve, reject) => {
    const request = http.get(origin + path, { headers }, response => { response.resume(); resolve(response.statusCode!); });
    request.on('error', reject);
  });
}

/** Request a preview origin without DNS: connect to loopback with the expected Host. */
function viaHost(origin: string, path: string, headers: http.OutgoingHttpHeaders = {}): Promise<{ status: number; headers: http.IncomingHttpHeaders; body: string }> {
  const url = new URL(origin);
  return new Promise((resolve, reject) => {
    const request = http.request({ host: '127.0.0.1', port: Number(url.port), path, method: 'GET', headers: { host: url.host, ...headers } }, response => {
      let body = ''; response.setEncoding('utf8'); response.on('data', chunk => { body += chunk; });
      response.on('end', () => resolve({ status: response.statusCode!, headers: response.headers, body }));
    });
    request.on('error', reject); request.end();
  });
}

describe('remotely reachable app previews', () => {
  it('serves cookie-authenticated per-app origins on a configured preview hostname', async () => {
    const app = http.createServer((_request, response) => { response.setHeader('content-type', 'text/html'); response.end('<h1>Remote app</h1>'); });
    await new Promise<void>(resolve => app.listen(0, '127.0.0.1', resolve));
    cleanups.push(() => new Promise<void>(resolve => { app.closeAllConnections(); app.close(() => resolve()); }));
    const previews = new AppPreviews({ parentOrigin: () => 'http://laptop.example.test:8080',
      hostname: 'laptop.example.test', bind: '127.0.0.1',
      forward: async () => (app.address() as AddressInfo).port, unforward: () => undefined });
    cleanups.push(() => previews.dispose());
    const opened = await previews.open(3000);
    expect(opened.origin).toMatch(/^http:\/\/laptop\.example\.test:\d+$/);
    expect(new URL(opened.origin).port).not.toBe('0');
    const launch = new URL(previews.launch(3000).url);
    const login = await viaHost(opened.origin, launch.pathname);
    expect(login.status).toBe(303); expect(login.headers['set-cookie']?.[0]).toContain('HttpOnly');
    expect((await viaHost(opened.origin, launch.pathname)).status).toBe(403); // one use only
    const cookie = login.headers['set-cookie']![0].split(';')[0];
    expect((await viaHost(opened.origin, '/')).status).toBe(401);
    const page = await viaHost(opened.origin, '/', { cookie });
    expect(page.status).toBe(200); expect(page.body).toContain('Remote app');
    expect(page.headers['content-security-policy']).toContain('frame-ancestors http://laptop.example.test:8080');
  });

  it('rejects a non-http public hosting request until a preview hostname is supplied', async () => {
    const { startServe } = await import('../src/serve/server.js');
    const base = { workspace: process.cwd(), file: 'no-such-harness.dml', sandbox: true, network: true, allowPreviews: true, port: 0, token: 'x'.repeat(32), stateDir: '.pi/deepclause/serve-preview-test' } as const;
    await expect(startServe({ ...base, host: '0.0.0.0', publicUrl: 'https://example.test' } as never))
      .rejects.toThrow('TLS-terminating reverse proxy');
    await expect(startServe({ ...base, allowPreviews: false, previewHost: 'example.test' } as never)).rejects.toThrow('requires app previews');
    await expect(startServe({ ...base, host: '0.0.0.0', publicUrl: 'http://example.test:8080' } as never))
      .rejects.toThrow('--preview-host');
    await expect(startServe({ ...base, host: '0.0.0.0', publicUrl: 'http://example.test:8080', previewHost: 'http://example.test' } as never))
      .rejects.toThrow('bare hostname');
  });
});

describe('isolated HTTP app previews', () => {
  it('requires launch authentication, serves root-relative assets, and never forwards credentials or app cookies', async () => {
    const { previews, seen } = await fixture();
    const app = await previews.open(3000);
    expect((await fetch(app.origin)).status).toBe(401);
    const { cookie, launch } = await login(previews);
    expect((await fetch(launch.url, { redirect: 'manual' })).status).toBe(403);
    const response = await fetch(app.origin, { headers: { cookie: cookie + '; host_secret=private', authorization: 'Bearer WORK_SECRET' } });
    expect(await response.text()).toContain('Guest app');
    expect(response.headers.get('set-cookie')).toBeNull();
    expect(response.headers.get('access-control-allow-origin')).toBeNull();
    expect(response.headers.get('content-security-policy')).toContain('frame-ancestors http://127.0.0.1:8080');
    expect(response.headers.get('content-security-policy')).toContain("connect-src 'self'");
    expect(seen[0].authorization).toBeUndefined(); expect(seen[0].cookie).toBeUndefined();
    expect((await fetch(app.origin + '/asset.js', { headers: { cookie } })).headers.get('content-type')).toBe('text/javascript');
    expect(JSON.stringify(previews.list())).not.toContain(cookie.split('=')[1]);
  });
  it('rejects foreign Host/Origin, cross-site requests, bad launch, and external/malformed redirects', async () => {
    const { previews } = await fixture(), { origin, cookie } = await login(previews);
    expect(await raw(origin, '/', { host: 'evil.example', cookie })).toBe(403);
    expect((await fetch(origin, { headers: { cookie, origin: 'http://evil.example' } })).status).toBe(403);
    expect((await fetch(origin, { headers: { cookie, 'sec-fetch-site': 'cross-site' } })).status).toBe(403);
    expect((await fetch(origin + '/__dc_launch/not-a-capability')).status).toBe(403);
    for (const route of ['/escape', '/bad-redirect']) expect((await fetch(origin + route, { headers: { cookie }, redirect: 'manual' })).status).toBe(502);
    const redirect = await fetch(origin + '/redirect', { headers: { cookie }, redirect: 'manual' });
    expect(redirect.status).toBe(302); expect(redirect.headers.get('location')).toBe('/asset.js');
  });
  it('coalesces publication, caps it, closes only owned ports, and revokes origins on reset', async () => {
    const { previews, forward, unforward } = await fixture();
    const [a, b] = await Promise.all([previews.open(3000), previews.open(3000)]); expect(a).toEqual(b); expect(forward).toHaveBeenCalledTimes(1);
    await previews.open(3001); await previews.open(3002); await expect(previews.open(3003)).rejects.toThrow('three');
    await previews.close(3456); expect(unforward).not.toHaveBeenCalled();
    await previews.close(3000); expect(unforward).toHaveBeenCalledWith(3000); await expect(fetch(a.origin)).rejects.toThrow();
    previews.reset(); expect(previews.list()).toEqual([]); expect(() => previews.launch(3001)).toThrow('No live');
    await previews.dispose(); await expect(previews.open(3000)).rejects.toThrow('closed');
  });
  it('does not publish after shutdown races an in-flight open', async () => {
    const { previews, forward } = await fixture();
    let done!: (port: number) => void;
    forward.mockImplementationOnce(() => new Promise<number>(resolve => { done = resolve; }));
    const opening = previews.open(3000); await vi.waitFor(() => expect(done).toBeTypeOf('function'));
    const rejected = expect(opening).rejects.toThrow('closed'), closing = previews.dispose(); done(12345);
    await rejected; await closing; expect(previews.list()).toEqual([]);
  });
  it('revokes a new forward when cancellation races publication', async () => {
    const { previews, forward, unforward } = await fixture();
    let done!: (port: number) => void;
    forward.mockImplementationOnce(() => new Promise<number>(resolve => { done = resolve; }));
    const controller = new AbortController(), opening = previews.open(3000, controller.signal);
    await vi.waitFor(() => expect(done).toBeTypeOf('function'));
    const rejected = expect(opening).rejects.toThrow('closed'); controller.abort(); done(12345); await rejected;
    expect(previews.list()).toEqual([]); expect(unforward).toHaveBeenCalledWith(3000);
  });
  it('validates guest-only ports and rejects nonlocal preview origins', async () => {
    for (const value of [0, 22, 65536, 3000.1, '3000', NaN]) expect(() => appPort(value)).toThrow('1024');
    const previews = new AppPreviews({ parentOrigin: () => 'https://example.com', forward: async () => 1234, unforward: () => {} });
    await expect(previews.open(3000)).rejects.toThrow('HTTP Work origin'); await previews.dispose();
  });
  it('keeps the bash preview action opt-in and rejects mixed actions', async () => {
    const disabled = await createReplToolset({ workspacePath: '.', toolNames: ['bash'] }); cleanups.push(() => disabled.dispose());
    expect(disabled.tools.get('bash')!.parameters.properties).not.toHaveProperty('previewPort');
    await expect(disabled.tools.get('bash')!.execute({ previewPort: 3000 })).rejects.toThrow('disabled');
    const open = vi.fn(async port => ({ port })), close = vi.fn();
    const enabled = await createReplToolset({ workspacePath: '.', toolNames: ['bash'], previews: { open, close } }); cleanups.push(() => enabled.dispose());
    expect(await enabled.tools.get('bash')!.execute({ previewPort: 3000 })).toEqual({ port: 3000 });
    await expect(enabled.tools.get('bash')!.execute({ previewPort: 3000, command: 'echo wrong' })).rejects.toThrow('Choose one');
  });
});
