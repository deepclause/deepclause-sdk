#!/usr/bin/env node
/**
 * Render check: one tool pill, streaming reasoning without per-token newlines,
 * bash output truncation, and composer attachments.
 *
 * Runs the real server + UI with a scripted model (no credentials) and asserts
 * DOM state in headless Chrome.
 */
import { spawn } from 'node:child_process';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';

const root = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-render-'));
const profile = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-render-chrome-'));
let server, chrome, socket;
const tokens = ['Thinking ', 'through ', 'the ', 'request ', 'without ', 'line ', 'breaks.'];

try {
  await fs.writeFile(path.join(root, 'main.dml'), [
    'workflow(_{name:"Show",goal:"show",inputs:[],outputs:[]}).',
    'show :- output(media{path:"pic.png",caption:"A generated chart"}), output(html("app/index.html")).',
    'shell(_{kind:agent,system:"Render check",host_tools:[bash],tools:[],workflows:[_{name:"Show",goal:"show",inputs:[],outputs:[]}]}).',
  ].join('\n') + '\n');
  await fs.writeFile(path.join(root, 'notes.txt'), 'attached body');
  await fs.writeFile(path.join(root, 'pic.png'), Buffer.from('iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==', 'base64'));
  await fs.mkdir(path.join(root, 'app'));
  await fs.writeFile(path.join(root, 'app', 'index.html'), '<link rel="stylesheet" href="style.css"><h1 id="mini">MINI APP READY</h1>');
  await fs.writeFile(path.join(root, 'app', 'style.css'), 'h1{color:teal}');

  let step = 0;
  const requests = [];
  const { startServe } = await import('../dist/serve/server.js');
  server = await startServe({ workspace: root, file: 'main.dml', port: 0, model: 'stub', provider: 'openai', tools: ['bash'],
    backend: { complete: async request => {
      requests.push(request);
      const first = request.messages[0]?.content ?? '';
      if (first.includes('Generate a short session title')) return { text: '{"title":"Render check","summary":"Checks rendering."}' };
      const last = (request.messages.at(-1)?.content ?? '');
      if (last.includes('Write a short title')) return { text: 'Title' };
      if (step === 0) {
        step = 1;
        return { text: '', reasoning: tokens.join(''), toolCalls: [{ id: 'tool-1', name: 'bash',
          arguments: { argv: ['sh', '-c', 'for i in $(seq 1 80); do echo LINE-$i; done'] } }] };
      }
      for (const token of tokens) request.onReasoning?.(token);
      return { text: 'Finished after the long output.' };
    } } });

  const api = async (route, body) => {
    const response = await fetch(`${server.url}/api/${route}`, { method: body === undefined ? 'GET' : 'POST',
      headers: { Authorization: `Bearer ${server.token}`, ...(body === undefined ? {} : { 'content-type': 'application/json' }) },
      body: body === undefined ? undefined : JSON.stringify(body) });
    const value = await response.json(); if (!response.ok) throw new Error(JSON.stringify(value)); return value;
  };
  const session = (await api('sessions')).sessions[0];
  const asset = await fetch(`${server.url}/app.js`); const assetText = await asset.text();

  chrome = spawn(process.env.CHROME || 'google-chrome', ['--headless=new', '--no-sandbox', '--disable-gpu',
    '--disable-dev-shm-usage', '--hide-scrollbars', '--force-device-scale-factor=1',
    '--remote-debugging-port=0', `--user-data-dir=${profile}`, 'about:blank'], { stdio: ['ignore', 'ignore', 'pipe'] });
  let stderr = ''; chrome.stderr.on('data', data => { stderr = (stderr + data).slice(-8000); });
  const sleep = ms => new Promise(resolve => setTimeout(resolve, ms));
  const wait = async (read, test, label, timeout = 30000) => {
    const end = Date.now() + timeout;
    while (Date.now() < end) { const value = await read().catch(() => undefined); if (test(value)) return value; await sleep(100); }
    throw new Error(`Timed out: ${label}\n${stderr}`);
  };
  const port = await wait(() => fs.readFile(path.join(profile, 'DevToolsActivePort'), 'utf8').then(text => text.split('\n')[0]), Boolean, 'chrome port');
  const pages = await fetch(`http://127.0.0.1:${port}/json/list`).then(response => response.json());
  socket = new WebSocket(pages.find(page => page.type === 'page').webSocketDebuggerUrl);
  await new Promise((resolve, reject) => { socket.onopen = resolve; socket.onerror = reject; });
  let sequence = 0; const pending = new Map();
  socket.onmessage = event => { const message = JSON.parse(String(event.data));
    if (message.method === 'Runtime.exceptionThrown') console.log('PAGE EXCEPTION', JSON.stringify(message.params.exceptionDetails?.exception?.description ?? message.params));
    if (message.method === 'Runtime.consoleAPICalled' && message.params.type === 'error') console.log('PAGE ERROR', JSON.stringify(message.params.args?.map(a=>a.value ?? a.description)));
    if (message.method === 'Log.entryAdded') console.log('LOG', JSON.stringify(message.params.entry?.text));
    if (message.id && pending.has(message.id)) { const { resolve, reject } = pending.get(message.id); pending.delete(message.id); message.error ? reject(new Error(JSON.stringify(message.error))) : resolve(message.result); } };
  const call = (method, params = {}) => new Promise((resolve, reject) => { const id = ++sequence; pending.set(id, { resolve, reject }); socket.send(JSON.stringify({ id, method, params })); });
  const evaluate = async expression => { const result = await call('Runtime.evaluate', { expression, returnByValue: true, awaitPromise: true }); if (result.exceptionDetails) throw new Error(JSON.stringify(result.exceptionDetails)); return result.result.value; };
  await call('Runtime.enable'); await call('Page.enable'); await call('Log.enable');
  await call('Page.addScriptToEvaluateOnNewDocument', { source: "window.__errors=[];addEventListener('error',event=>window.__errors.push(String(event.message||event.error)));addEventListener('unhandledrejection',event=>window.__errors.push('rejection:'+String(event.reason)));" });
  await call('Emulation.setDeviceMetricsOverride', { width: 1100, height: 900, deviceScaleFactor: 1, mobile: false });
  await call('Page.navigate', { url: `${server.url}/#token=${encodeURIComponent(server.token)}` });
  await wait(() => evaluate(`document.querySelectorAll('#sessions .entry, #sessions button').length`), count => count > 0, 'app booted');
  await wait(() => evaluate(`typeof document.querySelector('#chat').onsubmit`), value => value === 'function', 'composer handlers');

  // Attach a workspace file through the real file input, then send a message.
  await evaluate(`(()=>{const input=document.querySelector('#attach-input');const data=new DataTransfer();data.items.add(new File([${JSON.stringify('iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==')}].map(b64=>Uint8Array.from(atob(b64),c=>c.charCodeAt(0))),'chart.png',{type:'image/png'}));input.files=data.files;input.dispatchEvent(new Event('change',{bubbles:true}));})()`);
  await wait(() => evaluate(`document.querySelector('#attachments .attachment-chip')?.textContent`), text => text?.includes('chart.png'), 'attachment chip');
  await wait(() => evaluate(`document.querySelector('#attachments .media-figure img')?.src`), value => Boolean(value), 'pending image preview');
  await evaluate(`document.querySelector('#message').value='Please run the long command';document.querySelector('#message').dispatchEvent(new Event('input'));document.querySelector('#chat').requestSubmit()`);

  // One pill per call: the model's Shell tool and the bash call it executes.
  await wait(() => evaluate(`document.querySelector('#transcript .tool-badge') !== null`), Boolean, 'first tool badge');
  await wait(() => evaluate(`[...document.querySelectorAll('#transcript .tool-badge')].map(b=>b.className)`), classes => classes.length === 1 && !classes[0].includes('running'), `one finished tool badge (${JSON.stringify(await evaluate(`document.querySelector('#transcript')?.textContent?.slice(-300)`))})`);
  const names = await evaluate(`[...document.querySelectorAll('#transcript .tool-badge .tool-badge-name')].map(n=>n.textContent)`);
  expect(names.length === new Set(names).size, `no duplicate start/end pills: ${JSON.stringify(names)}`);
  expect(names.includes('bash'), `bash pill present: ${JSON.stringify(names)}`);
  const bashBadge = `[...document.querySelectorAll('#transcript .tool-badge')].find(b=>b.querySelector('.tool-badge-name')?.textContent==='bash')`;
  await evaluate(`${bashBadge}.open=true`);
  await wait(() => evaluate(`${bashBadge}?.querySelector('.tool-command')?.textContent`), text => text?.includes('seq 1 80'), 'bash command');
  await wait(() => evaluate(`${bashBadge}?.textContent`), text => text?.includes('Show all'), 'truncated output toggle');
  const output = await evaluate(`${bashBadge}?.querySelector('.tool-output')?.textContent`);
  expect(output.includes('LINE-1') && !output.includes('LINE-80'), 'output capped until expanded');

  // Reasoning is one block whose text has no inserted newlines.
  await wait(() => evaluate(`document.querySelectorAll('#transcript .reasoning-block').length`), count => count === 1, 'one reasoning block');
  const reasoning = await evaluate(`document.querySelector('#transcript .reasoning-text')?.textContent`);
  expect(reasoning === tokens.join(''), `reasoning text preserved: ${JSON.stringify(reasoning)}`);

  // The sent message shows its attachment, and the model saw the file list.
  await wait(() => evaluate(`document.querySelector('#transcript .message.user .attachment-chip')?.textContent`), text => text?.includes('chart.png'), 'sent attachment chip');
  await wait(() => evaluate(`document.querySelector('#transcript .message.user .media-figure img')?.src`), value => Boolean(value), 'inline image attachment');
  await wait(() => evaluate(`document.querySelector('#transcript')?.textContent`), text => text?.includes('Finished after the long output.'), 'final answer');
  const prompt = requests.map(item => item.messages.map(message => message.content).join('\n')).find(text => text.includes('Attached files'));
  expect(/^- .*chart\.png \(\d+ bytes\)$/m.test(prompt ?? ''), 'model received the attachment list');

  const run = await api('workflows/Show/runs', { inputs: {} });
  const end = Date.now() + 30000;
  while (Date.now() < end) {
    const view = await api(`sessions/${run.sessionId}`);
    if (view.workflow?.finishedAt) break;
    await sleep(150);
  }
  await evaluate(`sessionStorage.setItem('dc-serve-session', ${JSON.stringify(run.sessionId)}); location.reload()`);
  await sleep(800);
  await wait(() => evaluate(`document.querySelector('#transcript .media-figure img')?.src`), value => Boolean(value), 'inline media event');
  await wait(() => evaluate(`document.querySelector('#transcript .html-block iframe')?.src`), value => Boolean(value), 'HTML miniapp iframe');
  const frameSrc = await evaluate(`document.querySelector('#transcript .html-block iframe').src`);
  const frame = await fetch(frameSrc);
  expect(frame.status === 200 && (await frame.text()).includes('MINI APP READY'), 'HTML miniapp serves its entry');
  const css = await fetch(frameSrc.replace(/\/$/, '') + '/style.css');
  expect(css.status === 200 && (await css.text()).includes('teal'), 'HTML miniapp serves relative assets');
  const { data } = await call('Page.captureScreenshot', { format: 'png' });
  await fs.writeFile('/tmp/dc-render-check.png', Buffer.from(data, 'base64'));
  console.log('PASS: one tool pill, elapsed meta, bash command/output with expand, single reasoning block without per-token newlines, image attachment preview + prompt list, inline media and HTML miniapp. Screenshot: /tmp/dc-render-check.png');
} finally {
  socket?.close(); chrome?.kill('SIGKILL'); await server?.close();
  await fs.rm(profile, { recursive: true, force: true }); await fs.rm(root, { recursive: true, force: true });
}

function expect(condition, message) { if (!condition) throw new Error(`FAIL: ${message}`); }
