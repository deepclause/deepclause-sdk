import { afterEach, describe, expect, it } from 'vitest';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';
import * as http from 'node:http';
import { startServe, type ServeOptions } from '../src/serve/server.js';

const resources: Array<() => Promise<void>> = [];
afterEach(async () => { for (const close of resources.splice(0).reverse()) await close(); });
const token = 'test-request-checks-token-at-least-24-characters';
const origin = 'http://work.example.test:8080';
async function options(extra: Partial<ServeOptions> = {}): Promise<ServeOptions> {
  const workspace = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-request-checks-'));
  resources.push(() => fs.rm(workspace, { recursive: true, force: true }));
  await fs.writeFile(path.join(workspace, 'harness.dml'), `
workflow(_{name:"Hello",goal:"hello",inputs:[],outputs:[_{name:"Result",type:string}]}).
hello("world").
`);
  return { workspace, file: 'harness.dml', port: 0, token, publicUrl: origin, tools: [],
    backend: { complete: async () => { throw new Error('No model calls expected'); } }, ...extra };
}
async function start(extra: Partial<ServeOptions> = {}) {
  const serve = await startServe(await options(extra));
  resources.push(() => serve.close());
  return serve;
}
async function request(serve: Awaited<ReturnType<typeof startServe>>, headers: Record<string, string> = {}, route = '/api/harness') {
  return new Promise<{ status: number | undefined; headers: http.IncomingHttpHeaders; body: string }>((resolve, reject) => {
    http.get({ hostname: '127.0.0.1', port: serve.address.port, path: route,
      headers: { Host: new URL(serve.url).host, Authorization: `Bearer ${token}`, ...headers } }, response => {
      let body = ''; response.on('data', chunk => { body += chunk; });
      response.on('end', () => resolve({ status: response.statusCode, headers: response.headers, body }));
    }).on('error', reject);
  });
}

describe('optional serve Host and Origin checks', () => {
  it.each([
    { label: 'default', options: {}, host: true, origin: true },
    { label: 'explicit enabled', options: { hostCheck: true, originCheck: true }, host: true, origin: true },
    { label: 'Host disabled only', options: { hostCheck: false }, host: false, origin: true },
    { label: 'Origin disabled only', options: { originCheck: false }, host: true, origin: false },
    { label: 'both disabled', options: { hostCheck: false, originCheck: false }, host: false, origin: false },
  ])('$label: independently gates UI/API requests without weakening bearer auth or granting CORS', async test => {
    const serve = await start(test.options);
    expect((await request(serve)).status).toBe(200); // Origin may be absent (curl/SSE).
    expect((await request(serve, { Origin: origin })).status).toBe(200);
    expect((await request(serve, { Host: 'alias.example.test:8080' })).status).toBe(test.host ? 403 : 200);
    expect((await request(serve, { Origin: 'https://foreign.example' })).status).toBe(test.origin ? 403 : 200);
    expect((await request(serve, { Origin: 'null' })).status).toBe(test.origin ? 403 : 200);
    expect((await request(serve, { Host: 'alias.example.test:8080', Origin: 'https://foreign.example' })).status).toBe(test.host || test.origin ? 403 : 200);
    expect((await request(serve, { Host: 'alias.example.test:8080', Authorization: '' }, '/')).status).toBe(test.host ? 403 : 200);
    expect((await request(serve, { Origin: 'https://foreign.example', Authorization: '' }, '/')).status).toBe(test.origin ? 403 : 200);
    const headers = { ...(!test.host ? { Host: 'alias.example.test:8080' } : {}), ...(!test.origin ? { Origin: 'https://foreign.example' } : {}) };
    expect((await request(serve, { ...headers, Authorization: '' })).status).toBe(401);
    expect((await request(serve, { ...headers, Authorization: 'Bearer incorrect-token' })).status).toBe(401);
    const accepted = await request(serve, headers);
    expect(accepted.status).toBe(200);
    expect(accepted.headers['access-control-allow-origin']).toBeUndefined();
    expect(accepted.headers['access-control-allow-credentials']).toBeUndefined();
    expect(accepted.headers['content-security-policy']).toContain("default-src 'self'");
    expect(serve.url).toBe(origin); // Untrusted Host never changes the canonical origin.
  });

  it.each([{}, { hostCheck: false }, { originCheck: false }])('still requires public-url on non-loopback while any check is enabled: %j', async checks => {
    await expect(startServe(await options({ host: '0.0.0.0', publicUrl: undefined, ...checks }))).rejects.toThrow('public-url');
  });

  it('permits non-loopback without public-url only when both checks are explicitly disabled', async () => {
    const serve = await start({ host: '0.0.0.0', publicUrl: undefined, hostCheck: false, originCheck: false });
    const result = await request(serve, { Host: `127.0.0.1:${serve.address.port}`, Origin: 'http://alias.example.test' });
    expect(result.status).toBe(200);
    expect((await request(serve, { Authorization: '' })).status).toBe(401);
  });

  it('never relaxes token, public URL scheme, or preview constraints when checks are disabled', async () => {
    const config = await options({ host: '0.0.0.0', publicUrl: undefined, hostCheck: false, originCheck: false });
    await expect(startServe({ ...config, token: undefined })).rejects.toThrow('explicit token');
    await expect(startServe({ ...config, token: 'short' })).rejects.toThrow('24');
    await expect(startServe({ ...config, publicUrl: 'ftp://example.test' })).rejects.toThrow('http or https');
    await expect(startServe({ ...config, sandbox: true, network: true, tools: ['bash'], allowPreviews: true })).rejects.toThrow('loopback');
  });
});
