#!/usr/bin/env node
/** Real Chrome + real server/SDK workers. Node >=22; CHROME may override binary. */
import { spawn } from 'node:child_process';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';
import { startServe } from '../dist/serve/server.js';

if (typeof WebSocket === 'undefined') throw new Error('Browser smoke requires Node >=22');
const workspace = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-serve-browser-'));
const profile = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-serve-chrome-'));
let chrome;
let socket;
let serve;
try {
  await fs.writeFile(path.join(workspace, 'example.dml'), `
uppercase(Text, Upper) :- string_upper(Text, Upper).
launch(Result) :- spawn(background,P), term_string(P,Result).
background :- output("background-start"), receive(_).
shell(_{kind:agent,system:"Concise",host_tools:[],tools:[],welcome:"Browser smoke",workflows:[
_{name:"Uppercase",goal:"uppercase",inputs:[_{name:"Text",type:string}],outputs:[_{name:"Upper",type:string}]},
_{name:"Launch",goal:"launch",inputs:[],outputs:[_{name:"Result",type:string}]}
]}).`);
  serve = await startServe({ workspace, file: 'example.dml', port: 0, model: 'smoke', provider: 'openai', backend: {
    complete: async request => {
      const diagram = request.messages.some(message => message.content.includes('Mermaid'));
      const text = diagram ? '```mermaid\nflowchart TD\nA[Start] --> B[Done]\n```' : '## Hello browser\n\n**Ready** to work.\n\n```html\n<button onclick="window.__unsafe=true">Example only</button>\n```\n\n<script>window.__unsafe=true</script><img src=x onerror="window.__unsafe=true"><iframe srcdoc="unsafe"></iframe>';
      request.onText?.(text);
      return { text, usage: { inputTokens: 1, outputTokens: 1, totalTokens: 2 } };
    },
  } });
  chrome = spawn(process.env.CHROME || 'google-chrome', ['--headless=new', '--no-sandbox', '--disable-gpu', '--disable-dev-shm-usage', '--remote-debugging-port=0', `--user-data-dir=${profile}`, 'about:blank'], { stdio: ['ignore', 'ignore', 'pipe'] });
  let errors = ''; chrome.stderr.on('data', chunk => { errors = (errors + chunk).slice(-10000); });
  const wait = async (read, predicate, label, timeout = 30000) => {
    const until = Date.now() + timeout;
    while (Date.now() < until) { const value = await read().catch(() => undefined); if (predicate(value)) return value; await new Promise(resolve => setTimeout(resolve, 100)); }
    throw new Error(`Browser smoke timed out: ${label}\n${errors}`);
  };
  const portFile = path.join(profile, 'DevToolsActivePort');
  const port = await wait(() => fs.readFile(portFile, 'utf8').then(text => text.split('\n')[0]), Boolean, 'Chrome debugging port');
  const pages = await fetch(`http://127.0.0.1:${port}/json/list`).then(response => response.json());
  socket = new WebSocket(pages.find(page => page.type === 'page').webSocketDebuggerUrl);
  await new Promise((resolve, reject) => { socket.onopen = resolve; socket.onerror = reject; });
  let next = 0; const pending = new Map(); const browserErrors = [];
  socket.onmessage = message => {
    const value = JSON.parse(String(message.data));
    if (value.method === 'Runtime.exceptionThrown') browserErrors.push(value.params.exceptionDetails.text);
    if (value.id) { const item = pending.get(value.id); if (!item) return; pending.delete(value.id); value.error ? item.reject(new Error(value.error.message)) : item.resolve(value.result); }
  };
  const call = (method, params = {}) => new Promise((resolve, reject) => { const id = ++next; pending.set(id, { resolve, reject }); socket.send(JSON.stringify({ id, method, params })); });
  const evaluate = async expression => {
    const result = await call('Runtime.evaluate', { expression, returnByValue: true, awaitPromise: true });
    if (result.exceptionDetails) throw new Error(JSON.stringify(result.exceptionDetails));
    return result.result.value;
  };
  await call('Runtime.enable');
  await call('Emulation.setDeviceMetricsOverride', { width: 1440, height: 1000, deviceScaleFactor: 1, mobile: false });
  await call('Page.navigate', { url: `${serve.url}/#token=${serve.token}` });
  await wait(() => evaluate(`document.querySelectorAll('#sessions button').length`), count => count === 1, 'initial Work session');
  await wait(() => evaluate(`document.querySelector('.brand-mark').naturalWidth > 0 && document.querySelector('#host-tools').textContent.includes('bash')`), Boolean, 'branding assets and bash capability');
  await evaluate(`document.fonts.ready`);
  if (process.env.SERVE_SCREENSHOT) await fs.writeFile(process.env.SERVE_SCREENSHOT, Buffer.from((await call('Page.captureScreenshot', { format: 'png' })).data, 'base64'));
  await evaluate(`document.querySelector('#workflows .entry button').click()`);
  await wait(() => evaluate(`document.querySelector('#modal .workflow-form textarea') !== null`), Boolean, 'workflow dialog');
  await evaluate(`document.querySelector('#modal textarea').value='smoke'; document.querySelector('#modal form').requestSubmit()`);
  await wait(() => evaluate(`document.querySelector('#transcript').textContent`), text => text?.includes('SMOKE'), 'typed workflow result');
  await wait(() => evaluate(`!document.querySelectorAll('#workflows .entry')[1].querySelector('button').disabled`), Boolean, 'foreground operation cleanup');
  await evaluate(`document.querySelector('#message').value='Show me a formatted answer'; document.querySelector('#chat').requestSubmit()`);
  await wait(() => evaluate(`document.querySelector('#transcript .markdown h2')?.textContent`), text => text === 'Hello browser', 'safe Markdown response');
  await wait(() => evaluate(`!document.querySelectorAll('#workflows .entry')[1].querySelector('button').disabled`), Boolean, 'chat cleanup');
  if (!(await evaluate(`document.querySelectorAll('#transcript .markdown h2').length === 1 && !window.__unsafe && !document.querySelector('#transcript script, #transcript iframe, #transcript img, #transcript [onclick]')`))) throw new Error('Markdown was duplicated or executable HTML escaped sanitization');
  await evaluate(`document.querySelectorAll('#workflows .entry')[1].querySelector('button').click()`);
  await wait(() => evaluate(`document.querySelector('#modal').open`), Boolean, 'launch dialog');
  await evaluate(`document.querySelector('#modal form').requestSubmit()`);
  await wait(() => evaluate(`document.querySelectorAll('.process-row').length`), count => count > 0, 'background process');
  await evaluate(`document.querySelector('.process-row .name').click()`);
  await wait(() => evaluate(`document.querySelector('#process-inspector').textContent`), text => text?.includes('background-start'), 'process logs');
  await evaluate(`document.querySelector('#trace').click()`);
  await wait(() => evaluate(`document.querySelectorAll('.trace-entry').length`), count => count > 0, 'execution trace');
  await evaluate(`document.querySelector('#modal-close').click(); [...document.querySelectorAll('.process-row button')].find(button => button.textContent.includes('Trace')).click()`);
  await wait(() => evaluate(`document.querySelectorAll('.trace-entry').length`), count => count > 0, 'process execution trace');
  await evaluate(`document.querySelector('#modal-close').click(); document.querySelector('#workflows .entry button:nth-child(2)').click()`);
  await wait(() => evaluate(`document.querySelector('.diagram-image') !== null`), Boolean, 'model-generated diagram');
  await evaluate(`document.querySelector('#modal-close').click(); document.querySelector('#new-session').click()`);
  await wait(() => evaluate(`document.querySelectorAll('#sessions button').length`), count => count === 2, 'second session');
  await wait(() => evaluate(`document.querySelectorAll('.process-row').length`), count => count === 0, 'independent session state');
  await evaluate(`document.querySelector('#sessions button').click()`);
  await wait(() => evaluate(`document.querySelectorAll('.process-row').length`), count => count > 0, 'switch back to live background process');
  if (process.env.SERVE_SCREENSHOT) await fs.writeFile(process.env.SERVE_SCREENSHOT.replace(/\.png$/, '-work.png'), Buffer.from((await call('Page.captureScreenshot', { format: 'png' })).data, 'base64'));
  await call('Emulation.setDeviceMetricsOverride', { width: 390, height: 844, deviceScaleFactor: 1, mobile: true });
  await evaluate(`document.querySelector('#dock-close').click(); document.querySelector('#sidebar-toggle').click()`);
  await wait(() => evaluate(`!document.querySelector('#sidebar').inert && document.querySelector('#sidebar').getBoundingClientRect().left >= -1`), Boolean, 'mobile navigation drawer');
  await evaluate(`document.querySelector('#sessions button').click(); document.querySelector('#process-toggle').click()`);
  await wait(() => evaluate(`!document.querySelector('#process-section').inert && document.querySelector('#process-section').getBoundingClientRect().right <= innerWidth + 1 && document.documentElement.scrollWidth <= innerWidth`), Boolean, 'mobile process panel without horizontal overflow');
  await evaluate(`document.querySelector('#dock-close').click()`);
  await wait(() => evaluate(`document.querySelector('#sidebar').getBoundingClientRect().right <= 1 && getComputedStyle(document.querySelector('#process-section')).display === 'none'`), Boolean, 'mobile panels fully dismissed');
  if (process.env.SERVE_SCREENSHOT) await fs.writeFile(process.env.SERVE_SCREENSHOT.replace(/\.png$/, '-mobile.png'), Buffer.from((await call('Page.captureScreenshot', { format: 'png' })).data, 'base64'));
  if (browserErrors.length) throw new Error('Browser exceptions: ' + browserErrors.join(', '));
  console.log('Serve browser smoke passed: branding, safe Markdown/streaming, workflow, process/logs, root/process traces, diagram, multiple sessions, mobile drawers.');
} finally {
  socket?.close();
  chrome?.kill('SIGKILL');
  await serve?.close();
  await new Promise(resolve => setTimeout(resolve, 200));
  await fs.rm(workspace, { recursive: true, force: true });
  await fs.rm(profile, { recursive: true, force: true });
}
