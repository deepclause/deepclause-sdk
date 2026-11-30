import { afterEach, describe, expect, it } from 'vitest';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';
import { startServe } from '../src/serve/server.js';

const directories: string[] = [];
const servers: Awaited<ReturnType<typeof startServe>>[] = [];
afterEach(async () => {
  for (const server of servers.splice(0)) await server.close();
  for (const directory of directories.splice(0)) await fs.rm(directory, { recursive: true, force: true });
});
const PNG = Buffer.from('iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==', 'base64');
const source = `workflow(_{name:"Show",goal:"show",inputs:[],outputs:[]}).
show :- display_media("pic.png","A chart"), display_html("app/index.html","An app").
shell(_{kind:agent,system:"Media",host_tools:[],tools:[],workflows:[_{name:"Show",goal:"show",inputs:[],outputs:[]}]}).`;

async function setup() {
  const root = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-media-'));
  directories.push(root);
  await fs.writeFile(path.join(root, 'main.dml'), source);
  await fs.writeFile(path.join(root, 'pic.png'), PNG);
  await fs.writeFile(path.join(root, 'clip.mp4'), Buffer.alloc(64, 1));
  await fs.writeFile(path.join(root, 'notes.txt'), 'plain');
  await fs.mkdir(path.join(root, 'app'));
  await fs.writeFile(path.join(root, 'app', 'index.html'), '<!doctype html><link rel="stylesheet" href="style.css"><h1 id="ok">mini</h1>');
  await fs.writeFile(path.join(root, 'app', 'style.css'), 'h1{color:teal}');
  const server = await startServe({ workspace: root, file: 'main.dml', port: 0, model: 'test', provider: 'openai', tools: [], backend: { complete: async () => ({ text: 'ok' }) } });
  servers.push(server);
  const session = (await fetch(`${server.url}/api/sessions`, { headers: { Authorization: `Bearer ${server.token}` } }).then(r => r.json())).sessions[0];
  const api = async (route: string, body?: unknown) => {
    const response = await fetch(`${server.url}/api/${route}`, { method: body === undefined ? 'GET' : 'POST',
      headers: { Authorization: `Bearer ${server.token}`, ...(body === undefined ? {} : { 'content-type': 'application/json' }) },
      body: body === undefined ? undefined : JSON.stringify(body) });
    return { status: response.status, value: await response.json() as any };
  };
  return { root, server, api, id: session.id as string };
}

describe('inline media and HTML miniapps', () => {
  it('issues path-bound media tokens, serves inline bytes with Range, and refuses non-media', async () => {
    const { api, server } = await setup();
    const issued = await api(`sessions/${(await api('sessions')).value.sessions[0].id}/media`, { path: 'pic.png' });
    expect(issued.status).toBe(201);
    expect(issued.value.mimeType).toBe('image/png');
    const url = new URL(issued.value.url);
    expect(url.origin).toBe(server.url);
    const image = await fetch(issued.value.url);
    expect(image.status).toBe(200);
    expect(image.headers.get('content-type')).toBe('image/png');
    expect(image.headers.get('content-disposition')).toBe('inline');
    expect(image.headers.get('x-content-type-options')).toBe('nosniff');
    const ranged = await fetch(issued.value.url, { headers: { range: 'bytes=0-3' } });
    expect(ranged.status).toBe(206);
    expect(ranged.headers.get('content-range')).toMatch(/^bytes 0-3\//);
    expect(Buffer.from(await ranged.arrayBuffer())).toEqual(PNG.subarray(0, 4));
    expect((await fetch(issued.value.url, { method: 'HEAD' })).status).toBe(200);
    expect((await fetch(`${server.url}/api/media/not-a-token`)).status).toBe(404);
    const video = await api(`sessions/${(await api('sessions')).value.sessions[0].id}/media`, { path: 'clip.mp4' });
    expect(video.value.mimeType).toBe('video/mp4');
    const text = await api(`sessions/${(await api('sessions')).value.sessions[0].id}/media`, { path: 'notes.txt' });
    expect(text.status).toBe(415);
    const traversal = await api(`sessions/${(await api('sessions')).value.sessions[0].id}/media`, { path: '../secret.png' });
    expect(traversal.status).toBeGreaterThanOrEqual(400);
  }, 60000);

  it('serves an HTML miniapp from its own directory with script sandbox and no path escape', async () => {
    const { api } = await setup();
    const id = (await api('sessions')).value.sessions[0].id;
    const issued = await api(`sessions/${id}/html`, { path: 'app/index.html' });
    expect(issued.status).toBe(201);
    const base = issued.value.url as string;
    const page = await fetch(base);
    expect(page.status).toBe(200);
    expect(page.headers.get('content-type')).toContain('text/html');
    const csp = page.headers.get('content-security-policy') ?? '';
    expect(csp).toContain('sandbox allow-scripts');
    expect(csp).toContain(`connect-src ${new URL(base).origin}`);
    expect(csp).toContain('form-action \'none\'');
    expect(await page.text()).toContain('mini');
    const asset = await fetch(base.replace(/\/$/, '') + '/style.css');
    expect(asset.status).toBe(200);
    expect(asset.headers.get('content-type')).toContain('text/css');
    expect(await asset.text()).toContain('teal');
    expect((await fetch(base.replace(/\/$/, '') + '/../notes.txt')).status).toBe(404);
    expect((await fetch(base.replace(/\/$/, '') + '/missing.css')).status).toBe(404);
    expect((await api(`sessions/${id}/html`, { path: 'notes.txt' })).status).toBe(415);
  }, 60000);

  it('renders media and HTML through the DML display predicates', async () => {
    const { api } = await setup();
    const run = await api('workflows/Show/runs', { inputs: {} });
    expect(run.status).toBe(202);
    const end = Date.now() + 30000;
    while (Date.now() < end) {
      const view = (await api(`sessions/${run.value.sessionId}`)).value;
      if (view.workflow?.finishedAt) break;
      await new Promise(resolve => setTimeout(resolve, 100));
    }
    const events = (await api(`events/history?sessionId=${run.value.sessionId}`)).value.events
      .filter((event: any) => event.kind === 'runtime').map((event: any) => event.payload);
    const media = events.find((event: any) => event.type === 'media');
    expect(media?.media ?? media).toMatchObject({ path: 'pic.png', caption: 'A chart', mimeType: 'image/png' });
    const html = events.find((event: any) => event.type === 'html');
    expect(html?.html ?? html).toMatchObject({ path: 'app/index.html', caption: 'An app' });
  }, 60000);

  it('records a renderable MIME on image attachments', async () => {
    const { api } = await setup();
    const id = (await api('sessions')).value.sessions[0].id;
    const accepted = await api(`sessions/${id}/operations`, { kind: 'chat', text: 'What is in the image?', attachments: [{ path: 'pic.png' }] });
    expect(accepted.status).toBe(202);
    const end = Date.now() + 20000;
    while (Date.now() < end) {
      const view = (await api(`sessions/${id}`)).value;
      if (!view.operation) break;
      await new Promise(resolve => setTimeout(resolve, 100));
    }
    const events = (await api(`events/history?sessionId=${id}`)).value.events;
    const started = events.find((event: any) => event.kind === 'operation_started' && event.payload.kind === 'chat');
    expect(started.payload.attachments[0]).toMatchObject({ path: 'pic.png', name: 'pic.png', mimeType: 'image/png' });
  }, 60000);
});
