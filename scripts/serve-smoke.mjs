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
initialize(_,_,state{turns:0},continue) :- system("Hook initialization context").
message(C,S0,state{turns:N},D) :- get_dict(turns,S0,Previous),N is Previous+1,get_dict(message,C,Text),get_dict(source,C,Source),
 (Source==process -> D=reply(Text);Text=="Hook background" -> agent_self(Main),spawn(report_back(Main),_),D=reply("Background worker started");Text=="Hook direct" -> format(string(Reply),"Hook reply ~d",[N]),D=reply(Reply);user("Hook counter {N}"),D=continue).
report_back(Main) :- sleep(200),agent_post(Main,message{text:"Background result delivered while the UI was absent"},_).
shell(_{kind:agent,system:"Concise",inbox:_{sources:[process]},hooks:_{on_start:"initialize",on_message:"message"},host_tools:[],tools:[_{name:"AgentUpper",description:"Uppercase assistant input",goal:"uppercase",inputs:[_{name:"Text",type:string}],outputs:[_{name:"Upper",type:string}]}],welcome:"Browser smoke",workflows:[
_{name:"Uppercase",goal:"uppercase",inputs:[_{name:"Text",type:string}],outputs:[_{name:"Upper",type:string}]},
_{name:"Launch",goal:"launch",inputs:[],outputs:[_{name:"Result",type:string}]}
]}).`);
  let assistantCalls = 0;
  const serveOptions = { workspace, file: 'example.dml', port: 0, model: 'smoke', provider: 'openai', backend: {
    complete: async request => {
      if (request.messages[0]?.content.includes('Generate a short session title')) return { text: 'Browser formatting discussion', usage: { inputTokens: 1, outputTokens: 1, totalTokens: 2 } };
      const latestUser = request.messages.filter(message => message.role === 'user' && !message.content.startsWith('Hook counter')).at(-1);
      if (latestUser?.content.includes('Continue the formatting discussion') && !request.messages.some(message => message.role === 'user' && message.content.includes('Show me a formatted answer'))) throw new Error('Conversation memory was not restored');
      const diagram = request.messages.some(message => message.content.includes('Mermaid'));
      if (!diagram) {
        assistantCalls++;
        if (request.messages.filter(message => message.content === 'Hook initialization context').length !== 1) throw new Error('Hook initialization missing or replayed');
      }
      const text = diagram ? '```mermaid\nflowchart TD\nA[Start] --> B[Done]\n```' : '## Hello browser\n\n**Ready** to work.\n\n```html\n<button onclick="window.__unsafe=true">Example only</button>\n```\n\n<script>window.__unsafe=true</script><img src=x onerror="window.__unsafe=true"><iframe srcdoc="unsafe"></iframe>';
      request.onText?.(text);
      return { text, usage: { inputTokens: 1, outputTokens: 1, totalTokens: 2 } };
    },
  } };
  serve = await startServe(serveOptions);
  const api = async (route, body, method = body === undefined ? 'GET' : 'POST') => fetch(`${serve.url}/api/${route}`, { method, headers: { Authorization: `Bearer ${serve.token}`, ...(body === undefined ? {} : { 'Content-Type': 'application/json' }) }, body: body === undefined ? undefined : JSON.stringify(body) }).then(response => response.json());
  const agentId = (await api('sessions')).sessions[0].id;
  chrome = spawn(process.env.CHROME || 'google-chrome', ['--headless=new', '--no-sandbox', '--disable-gpu', '--disable-dev-shm-usage', '--remote-debugging-port=0', `--user-data-dir=${profile}`, 'about:blank'], { stdio: ['ignore', 'ignore', 'pipe'] });
  let errors = ''; chrome.stderr.on('data', chunk => { errors = (errors + chunk).slice(-10000); });
  const wait = async (read, predicate, label, timeout = 30000) => {
    if (process.env.SERVE_SMOKE_VERBOSE) console.log('Smoke:', label);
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
  await wait(() => evaluate(`document.querySelector('.brand-mark').naturalWidth > 0`), Boolean, 'branding assets');
  if (!(await evaluate(`!document.querySelector('#sidebar #tools, #sidebar #host-tools') && !document.querySelector('#sidebar').textContent.includes('Assistant tools') && document.querySelector('#info').nextElementSibling.id === 'runs-toggle'`))) throw new Error('Capabilities must be in Info only, beside the task controls');
  await evaluate(`document.querySelector('#info').click()`);
  await wait(() => evaluate(`document.querySelector('#modal').open && document.querySelector('#modal #host-tools').textContent.includes('bash') && document.querySelector('#modal #tools').textContent.includes('AgentUpper')`), Boolean, 'Info modal with assistant tools and host capabilities');
  if (process.env.SERVE_SCREENSHOT) await fs.writeFile(process.env.SERVE_SCREENSHOT.replace(/\.png$/, '-info.png'), Buffer.from((await call('Page.captureScreenshot', { format: 'png' })).data, 'base64'));
  await evaluate(`document.querySelector('#modal-close').click()`);
  await evaluate(`document.fonts.ready`);
  if (process.env.SERVE_SCREENSHOT) await fs.writeFile(process.env.SERVE_SCREENSHOT, Buffer.from((await call('Page.captureScreenshot', { format: 'png' })).data, 'base64'));
  await evaluate(`document.querySelector('#workflows .entry button').click()`);
  await wait(() => evaluate(`document.querySelector('#modal .workflow-form textarea') !== null`), Boolean, 'workflow dialog');
  await evaluate(`document.querySelector('#modal textarea').value='smoke'; document.querySelector('#modal form').requestSubmit()`);
  await wait(() => evaluate(`document.querySelector('#workflow-run-pane').textContent`), text => text?.includes('SMOKE'), 'typed workflow result in run pane');
  if (!(await evaluate(`!document.querySelector('#chat').hidden && !document.querySelector('#workflow-sessions') && document.querySelector('#workflow-runs').textContent.includes('Uppercase')`))) throw new Error('Workflow runs must use the right task table, not the navigation');
  if ((await api(`sessions/${agentId}`)).operation) throw new Error('Workflow changed the agent foreground');
  await evaluate(`document.querySelector('#sessions button').click()`);
  await wait(() => evaluate(`!document.querySelector('#chat').hidden && !document.querySelector('#message').disabled`), Boolean, 'agent conversation composer');
  await evaluate(`document.querySelector('#message').value='Hook direct'; document.querySelector('#chat').requestSubmit()`);
  await wait(() => evaluate(`document.querySelector('#transcript').textContent.includes('Hook reply 1') && !document.querySelector('#chat button').disabled`), Boolean, 'direct DML hook reply');
  if (assistantCalls !== 0) throw new Error('Direct hook reply invoked the outer assistant');
  await evaluate(`document.querySelector('#message').value='Show me a formatted answer'; document.querySelector('#chat').requestSubmit()`);
  await wait(() => evaluate(`document.querySelector('#transcript .markdown h2')?.textContent`), text => text === 'Hello browser', 'safe Markdown response');
  await wait(() => evaluate(`!document.querySelectorAll('#workflows .entry')[1].querySelector('button').disabled`), Boolean, 'chat cleanup');
  await wait(() => evaluate(`document.querySelector('#sessions button').textContent.includes('Browser formatting discussion')`), Boolean, 'automatic agent title');
  if (!(await evaluate(`document.querySelectorAll('#transcript .markdown h2').length === 1 && !window.__unsafe && !document.querySelector('#transcript script, #transcript iframe, #transcript img, #transcript [onclick]')`))) throw new Error('Markdown was duplicated or executable HTML escaped sanitization');
  await evaluate(`document.querySelectorAll('#workflows .entry')[1].querySelector('button').click()`);
  await wait(() => evaluate(`document.querySelector('#modal').open`), Boolean, 'launch dialog');
  await evaluate(`document.querySelector('#modal form').requestSubmit()`);
  await wait(()=>evaluate(`document.querySelector('.run-details h3')?.textContent`),text=>text==='Launch','launch workflow in task pane');await evaluate(`Array.from(document.querySelectorAll('.run-details button')).find(b=>b.textContent==='Open full run').click()`);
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
  await wait(()=>evaluate(`Boolean(document.querySelector('.agent-editor[open]'))`),Boolean,'named Agent creation');
  await evaluate(`document.querySelector('.agent-editor input[aria-label="Agent name"]').value='Second smoke Agent';document.querySelector('.agent-editor input[type=checkbox]').checked=false;document.querySelector('.agent-editor form').requestSubmit()`);
  await wait(() => evaluate(`document.querySelectorAll('#sessions button').length`), count => count === 2, 'second session');
  await wait(() => evaluate(`document.querySelectorAll('.process-row').length`), count => count === 0, 'independent session state');
  // Sending reopens a saved chat; viewing history must not start its runtime.
  await api(`sessions/${agentId}/operations`, { kind: 'workflow', name: 'Launch', inputs: {} }); // Legacy low-level API remains supported.
  await wait(() => api(`sessions/${agentId}`), value => !value?.operation && value.managedProcesses.length === 1, 'agent-owned service');
  await api(`sessions/${agentId}`, undefined, 'DELETE');
  await evaluate(`[...document.querySelectorAll('#sessions button')].find(button => button.textContent.includes('Browser formatting discussion')).click()`);
  await wait(() => evaluate(`!document.querySelector('#continue-session') && !document.querySelector('#chat').hidden && !document.querySelector('#message').disabled && document.querySelector('#session-notice').textContent.includes('Send a message') && !document.querySelector('#workflows .entry button').disabled`), Boolean, 'saved agent with an editable composer, no extra Continue button and available workflows');
  await evaluate(`document.querySelectorAll('#workflows .entry')[1].querySelector('button:nth-child(2)').click()`);
  await wait(() => evaluate(`document.querySelector('.diagram-image') !== null`), Boolean, 'diagram available from archived history');
  if ((await api(`sessions/${agentId}`)).state !== 'closed') throw new Error('Viewing history or a diagram reopened the agent without a message');
  await evaluate(`document.querySelector('#modal-close').click(); document.querySelector('#message').value='Continue the formatting discussion'; document.querySelector('#chat').requestSubmit()`);
  await wait(() => evaluate(`!document.querySelector('#message').disabled && document.querySelector('#session-notice').textContent.includes('NOT restarted')`), Boolean, 'send-to-reopen with process-loss warning');
  await wait(() => evaluate(`document.querySelectorAll('#transcript .markdown h2').length`), count => count === 2, 'continued conversation memory and chat');
  await wait(() => api(`sessions/${agentId}`), value => !value?.operation, 'continued chat cleanup');
  await evaluate(`document.querySelector('a.api-link').click()`);
  await wait(() => evaluate(`document.querySelector('#api-content')?.textContent`), text => text?.includes('/api/workflows/Uppercase/runs') && text.includes('curl') && text.includes('DC_SERVE_TOKEN'), 'harness-specific curl documentation');
  if (await evaluate(`document.querySelector('#api-auth').hidden === false || document.querySelector('#api-content').textContent.includes(${JSON.stringify(serve.token)})`)) throw new Error('API docs lost tab authentication or exposed a bearer secret');
  await evaluate(`document.querySelector('a.btn[href="/"]').click()`);
  await wait(() => evaluate(`document.querySelectorAll('#workflow-runs tr[data-run-id]').length`), count => count === 2, 'return from API documentation');
  await evaluate(`[...document.querySelectorAll('#workflow-runs tr')].find(row=>row.textContent.includes('Launch')).querySelector('button').click()`);await wait(()=>evaluate(`document.querySelector('.run-details h3')?.textContent`),text=>text==='Launch','inspect prior run');await evaluate(`Array.from(document.querySelectorAll('.run-details button')).find(b=>b.textContent==='Open full run').click()`);
  await wait(() => evaluate(`document.querySelectorAll('.process-row').length`), count => count > 0, 'switch back to unaffected workflow background process');
  if (process.env.SERVE_SCREENSHOT) await fs.writeFile(process.env.SERVE_SCREENSHOT.replace(/\.png$/, '-work.png'), Buffer.from((await call('Page.captureScreenshot', { format: 'png' })).data, 'base64'));
  await call('Emulation.setDeviceMetricsOverride', { width: 390, height: 844, deviceScaleFactor: 1, mobile: true });
  await evaluate(`document.querySelector('#dock-close').click(); document.querySelector('#sidebar-toggle').click()`);
  await wait(() => evaluate(`!document.querySelector('#sidebar').inert && document.querySelector('#sidebar').getBoundingClientRect().left >= -1`), Boolean, 'mobile navigation drawer');
  await evaluate(`document.querySelector('#sidebar-toggle').click();document.querySelector('#process-toggle').click()`);
  await wait(() => evaluate(`!document.querySelector('#process-section').inert && document.querySelector('#process-section').getBoundingClientRect().right <= innerWidth + 1 && document.documentElement.scrollWidth <= innerWidth`), Boolean, 'mobile process panel without horizontal overflow');
  await evaluate(`document.querySelector('#dock-close').click()`);
  await wait(() => evaluate(`document.querySelector('#sidebar').getBoundingClientRect().right <= 1 && getComputedStyle(document.querySelector('#process-section')).display === 'none'`), Boolean, 'mobile panels fully dismissed');
  if (process.env.SERVE_SCREENSHOT) await fs.writeFile(process.env.SERVE_SCREENSHOT.replace(/\.png$/, '-mobile.png'), Buffer.from((await call('Page.captureScreenshot', { format: 'png' })).data, 'base64'));
  await evaluate(`document.querySelector('#info').click()`);
  await wait(() => evaluate(`document.querySelector('#modal').open && document.querySelector('#modal #host-tools').textContent.includes('bash')`), Boolean, 'mobile Info modal');
  await evaluate(`document.querySelector('#modal-close').click()`);
  await call('Emulation.setDeviceMetricsOverride', { width: 320, height: 740, deviceScaleFactor: 1, mobile: true });
  if (!(await evaluate(`document.documentElement.scrollWidth <= innerWidth`))) throw new Error('Narrow header overflowed after adding Info');
  // The same program loaded as a named slot must not strand file-labelled chats.
  const reopenOptions = { ...serveOptions, port: serve.address.port, token: serve.token, harness: 'main' };
  await serve.close(); serve = await startServe(reopenOptions);
  await call('Emulation.setDeviceMetricsOverride', { width: 1440, height: 1000, deviceScaleFactor: 1, mobile: false });
  await call('Page.reload');
  await wait(() => evaluate(`document.querySelectorAll('#sessions button').length`), count => count === 2, 'same two Agents after deployment alias change — no blank duplicate');
  await evaluate(`[...document.querySelectorAll('#sessions button')].find(button => button.textContent.includes('Browser formatting discussion')).click()`);
  await wait(() => evaluate(`!document.querySelector('#message').disabled && document.querySelector('.brand-name').textContent === 'DeepClause Harness' && !document.querySelector('#continue-session')`), Boolean, 'editable saved chat despite file/name alias');
  await evaluate(`document.querySelector('#message').value='Continue the formatting discussion'; document.querySelector('#chat').requestSubmit()`);
  await wait(() => evaluate(`document.querySelectorAll('#transcript .markdown h2').length`), count => count === 3, 'restored conversation after alias change');
  await wait(() => api(`sessions/${agentId}`), value => !value?.operation, 'alias chat cleanup');
  await wait(() => evaluate(`!document.querySelector('#chat button').disabled`), Boolean, 'alias composer ready');
  await evaluate(`document.querySelector('#message').value='Hook direct'; document.querySelector('#chat').requestSubmit()`);
  await wait(() => evaluate(`document.querySelector('#transcript').textContent.includes('Hook reply 5') && !document.querySelector('#chat button').disabled`), Boolean, 'hook state retained across actual restart');
  // Remove the web UI entirely: an HTTP-started child must still wake its owner.
  await call('Page.navigate',{url:'about:blank'});
  await wait(() => evaluate('location.href'), value => value === 'about:blank', 'web UI fully unloaded');
  await api(`sessions/${agentId}/operations`,{kind:'chat',text:'Hook background'});
  await wait(() => api(`sessions/${agentId}`), value => value?.backgroundMessages === 1 && !value.operation, 'headless inbox dispatch');
  await call('Page.navigate',{url:`${serve.url}/#token=${serve.token}`});
  await wait(() => evaluate(`document.querySelector('#transcript').textContent.includes('Background result delivered while the UI was absent') && document.querySelector('.message.background .message-label')?.textContent.includes('Background message')`), Boolean, 'background provenance and answer after returning to UI');
  await wait(() => evaluate(`Array.from(document.querySelectorAll('button')).some(button => button.textContent.includes('Pause background'))`), Boolean, 'inbox pause control');
  await evaluate(`document.querySelector('#transcript').scrollTop=document.querySelector('#transcript').scrollHeight`);
  await wait(() => evaluate(`JSON.parse(localStorage.getItem('dc-serve-background-read'))[${JSON.stringify(agentId)}]`), count => count === 1, 'background results marked read only at bottom');
  await evaluate(`document.querySelector('#transcript').scrollTop=0`);
  await api(`sessions/${agentId}/operations`,{kind:'chat',text:'Hook background'});
  await wait(() => api(`sessions/${agentId}`), value => value?.backgroundMessages === 2 && !value.operation, 'second background dispatch');
  await wait(() => evaluate(`document.querySelector('#sessions').textContent.includes('1 unread background')`), Boolean, 'unread result while scrolled up');
  await evaluate(`document.querySelector('#transcript').scrollTop=document.querySelector('#transcript').scrollHeight`);
  await wait(() => evaluate(`JSON.parse(localStorage.getItem('dc-serve-background-read'))[${JSON.stringify(agentId)}]`), count => count === 2, 'scrolling to results clears unread count');
  await evaluate(`[...document.querySelectorAll('button')].find(button=>button.textContent==='Pause background').click()`);
  await wait(() => evaluate(`[...document.querySelectorAll('button')].some(button=>button.textContent==='Resume background')`), Boolean, 'pause inbox UI');
  await evaluate(`[...document.querySelectorAll('button')].find(button=>button.textContent==='Resume background').click()`);
  await wait(() => evaluate(`[...document.querySelectorAll('button')].some(button=>button.textContent==='Pause background')`), Boolean, 'resume inbox UI');
  if (process.env.SERVE_SCREENSHOT) await fs.writeFile(process.env.SERVE_SCREENSHOT.replace(/\.png$/, '-inbox.png'), Buffer.from((await call('Page.captureScreenshot', {format:'png'})).data, 'base64'));
  // A real code/contract change must explain the restriction and offer New agent.
  await serve.close();
  const program = await fs.readFile(path.join(workspace, 'example.dml'), 'utf8');
  await fs.writeFile(path.join(workspace, 'example.dml'), program.replace('system:"Concise"', 'system:"Updated program"'));
  serve = await startServe(reopenOptions); await call('Page.reload');
  await wait(() => evaluate(`document.querySelectorAll('#sessions button').length`), count => count === 2, 'same saved Agents after genuine program change');
  await evaluate(`[...document.querySelectorAll('#sessions button')].find(button => button.textContent.includes('Browser formatting discussion')).click()`);
  await wait(() => evaluate(`document.querySelector('#message').disabled && !document.querySelector('#new-agent-from-history').hidden && document.querySelector('#session-notice').textContent.includes('current deployment') && !document.querySelector('#continue-session')`), Boolean, 'read-only history with explicit program mismatch, not a dead Continue button');
  await evaluate(`document.querySelector('#new-agent-from-history').click()`);
  await wait(()=>evaluate(`Boolean(document.querySelector('.agent-editor[open]'))`),Boolean,'new Agent form from saved history');
  await evaluate(`document.querySelector('.agent-editor input[aria-label="Agent name"]').value='Updated program Agent';document.querySelector('.agent-editor form').requestSubmit()`);
  await wait(() => evaluate(`!document.querySelector('#message').disabled && document.querySelector('#session-notice').hidden`), Boolean, 'working New agent action from incompatible history');
  if(!(await evaluate(`Array.from(document.querySelectorAll('#workflows .entry')).every(row=>row.querySelector('[aria-label="Workflow diagram"]') && row.querySelector('[aria-label="Edit a copy of bundled workflow"]'))`)))throw new Error('Bundled workflows lack consistent diagram/edit controls');
  if(!(await evaluate(`Array.from(document.querySelectorAll('#workflows [aria-label="Edit a copy of bundled workflow"]')).every(button=>button.disabled && button.title.includes('provenance'))`)))throw new Error('Legacy flattened workflows must not offer broad harness copying');
  const legacy=await api('workflows/from-deployment',{name:'Uppercase'});if(!legacy.error?.includes('provenance'))throw new Error('Missing actionable migration explanation for flattened workflow');
  if (browserErrors.length) throw new Error('Browser exceptions: ' + browserErrors.join(', '));
  console.log('Serve browser smoke passed: headless inbox delivery with restored background provenance, direct hook replies, mutable context and restored explicit hook state, branding, Info-only capabilities, safe Markdown/streaming, named agents and separate workflow runs, process/logs, traces, archived diagrams, send-to-reopen/memory/process-loss warning, authenticated curl docs, mobile drawers, narrow header, file/name alias continuation, and actionable genuine program-mismatch history.');
} finally {
  socket?.close();
  chrome?.kill('SIGKILL');
  await serve?.close();
  await new Promise(resolve => setTimeout(resolve, 200));
  await fs.rm(workspace, { recursive: true, force: true });
  await fs.rm(profile, { recursive: true, force: true });
}
