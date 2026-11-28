#!/usr/bin/env node
/** Real Chrome + AgentVM + serve. No model calls, external network, or user state. */
import { spawn } from 'node:child_process';
import * as fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import assert from 'node:assert/strict';
import { startServe } from '../dist/serve/server.js';
const root = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-preview-browser-'));
const profile = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-preview-chrome-'));
let chrome, socket, serve;
try {
  const command = 'mkdir -p /tmp/app; printf \'<h1>ISOLATED VM APP</h1><script src="/app.js"></script>\' >/tmp/app/index.html; printf \'document.body.dataset.ready="yes";try{parent.document.body.dataset.compromised="yes"}catch(e){document.body.dataset.isolated="yes"};fetch("/data.json").then(r=>r.json()).then(d=>document.body.dataset.answer=d.answer)\' >/tmp/app/app.js; printf \'{"answer":"42"}\' >/tmp/app/data.json; cd /tmp/app; python3 -m http.server 3000 --bind 0.0.0.0 >/tmp/app.log 2>&1 </dev/null &';
  await fs.writeFile(path.join(root,'app.dml'), `shell(_{kind:agent,system:"test",host_tools:[],tools:[],workflows:[_{name:"Start app",goal:"start",inputs:[],outputs:[]}]}).\nstart :- exec(bash(command:${JSON.stringify(command)},timeoutMs:60000),_),exec(bash(previewPort:3000),_).`);
  serve = await startServe({ workspace:root,file:'app.dml',port:0,sandbox:true,network:true,allowPreviews:true,model:'test',provider:'openai',backend:{complete:async()=>{throw Error('No model expected')}} });
  const api = async (route,body) => { const r=await fetch(serve.url+'/api/'+route,{method:body===undefined?'GET':'POST',headers:{authorization:'Bearer '+serve.token,...(body===undefined?{}:{'content-type':'application/json'})},body:body===undefined?undefined:JSON.stringify(body)});assert.ok(r.ok,await r.clone().text());return r.json(); };
  const run = await api('workflows/Start%20app/runs',{inputs:{}}), id=run.sessionId;
  async function wait(read,predicate,label,timeout=60000) { const end=Date.now()+timeout;while(Date.now()<end){try{const value=await read();if(predicate(value))return value;}catch{}await new Promise(r=>setTimeout(r,150));}throw Error('Timed out: '+label); }
  await wait(()=>api(`sessions/${id}/previews`),v=>v.previews.length===1,'VM app publication');
  // Wait for Python's imports/listener, not just the publication record.
  const launch = await api(`sessions/${id}/previews/3000/launch`,{});
  const login = await fetch(launch.url,{redirect:'manual'}), cookie=login.headers.get('set-cookie').split(';')[0], origin=new URL(launch.url).origin;
  await wait(()=>fetch(origin,{headers:{cookie}}),r=>r.status===200,'VM HTTP readiness');
  chrome = spawn(process.env.CHROME || 'google-chrome',['--headless=new','--no-sandbox','--disable-gpu','--disable-dev-shm-usage','--remote-debugging-port=0',`--user-data-dir=${profile}`,'about:blank'],{stdio:['ignore','ignore','pipe']});
  let errors='';chrome.stderr.on('data',chunk=>{errors=(errors+chunk).slice(-10000)});
  const port=await wait(()=>fs.readFile(path.join(profile,'DevToolsActivePort'),'utf8').then(s=>s.split('\n')[0]),Boolean,'Chrome');
  const pages=await fetch(`http://127.0.0.1:${port}/json/list`).then(r=>r.json());
  socket=new WebSocket(pages.find(p=>p.type==='page').webSocketDebuggerUrl);
  await new Promise((resolve,reject)=>{socket.onopen=resolve;socket.onerror=reject;});
  let next=0;const pending=new Map();
  socket.onmessage=event=>{const m=JSON.parse(String(event.data));if(m.id){const p=pending.get(m.id);if(p){pending.delete(m.id);m.error?p.reject(Error(m.error.message)):p.resolve(m.result);}}};
  const call=(method,params={})=>new Promise((resolve,reject)=>{const id=++next;pending.set(id,{resolve,reject});socket.send(JSON.stringify({id,method,params}));});
  const evaluate=async(expression,contextId)=>{const result=await call('Runtime.evaluate',{expression,contextId,returnByValue:true,awaitPromise:true});if(result.exceptionDetails)throw Error(JSON.stringify(result.exceptionDetails));return result.result.value;};
  await call('Page.enable'); await call('Runtime.enable');
  await call('Emulation.setDeviceMetricsOverride',{width:1440,height:1000,deviceScaleFactor:1,mobile:false});
  await call('Page.navigate',{url:`${serve.url}/#token=${serve.token}`});
  await wait(()=>evaluate(`document.querySelectorAll('#workflow-sessions button').length`),n=>n===1,'workflow run in UI');
  await evaluate(`document.querySelector('#workflow-sessions button').click()`);
  await wait(()=>evaluate(`!document.querySelector('#apps').hidden && !document.querySelector('#apps').disabled`),Boolean,'Apps action');
  await evaluate(`document.querySelector('#apps').click()`);
  await wait(()=>evaluate(`document.querySelector('.app-preview-row')?.textContent`),s=>s?.includes('3000'),'published app row');
  await evaluate(`document.querySelector('.app-preview-row button').click()`);
  await wait(()=>evaluate(`document.querySelector('.app-preview-frame')?.src`),Boolean,'preview iframe');
  const tree=await wait(()=>call('Page.getFrameTree'),v=>v.frameTree.childFrames?.length,'child frame');
  const child=tree.frameTree.childFrames[0].frame;
  const {executionContextId}=await call('Page.createIsolatedWorld',{frameId:child.id,worldName:'preview-smoke'});
  const result=await wait(()=>evaluate(`({ready:document.body.dataset.ready,isolated:document.body.dataset.isolated,answer:document.body.dataset.answer,origin:location.origin,token:sessionStorage.getItem('dc-serve-token')})`,executionContextId),v=>v.answer==='42','child script and root-relative fetch');
  assert.equal(result.ready,'yes');assert.equal(result.isolated,'yes');assert.equal(result.token,null);assert.equal(result.origin,origin);
  assert.equal(await evaluate(`document.body.dataset.compromised`),undefined);
  assert.equal(await evaluate(`document.querySelector('.app-preview-frame').sandbox.value`),'allow-scripts allow-same-origin allow-forms');
  if(process.env.SERVE_SCREENSHOT) await fs.writeFile(process.env.SERVE_SCREENSHOT,Buffer.from((await call('Page.captureScreenshot',{format:'png'})).data,'base64'));
  await evaluate(`document.querySelector('.app-preview-row button:last-child').click()`);
  await wait(()=>evaluate(`document.querySelectorAll('.app-preview-row').length`),n=>n===0,'close app publication');
  await assert.rejects(fetch(origin,{headers:{cookie}}));
  console.log('PASS: real VM app, isolated iframe, root-relative JS/fetch, no Work token or parent DOM access, publication cleanup');
} finally {
  socket?.close();
  if(chrome){const exited=new Promise(resolve=>chrome.once('exit',resolve));if(chrome.exitCode===null){chrome.kill('SIGTERM');await exited;}}
  await serve?.close(); await fs.rm(root,{recursive:true,force:true});await fs.rm(profile,{recursive:true,force:true});
}
