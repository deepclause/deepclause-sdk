import { expect, it } from 'vitest';
import * as fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import { startServe } from '../src/serve/server.js';

it.skipIf(process.env.DC_TEST_AGENTVM !== '1')('drafts inherit real AgentVM Bash, network and preview policy',async()=>{
  const root=await fs.mkdtemp(path.join(os.tmpdir(),'dc-draft-vm-'));let server:Awaited<ReturnType<typeof startServe>> | undefined;
  try {
    await fs.writeFile(path.join(root,'main.dml'),'shell(_{kind:agent,system:"No model needed",host_tools:[],tools:[],workflows:[]}).');
    server=await startServe({workspace:root,file:'main.dml',port:0,sandbox:true,network:true,allowPreviews:true,model:'test',provider:'openai',backend:{complete:async()=>{throw new Error('No model expected');}}});
    const host=server,api=async(route:string,body?:unknown,method=body===undefined ? 'GET' : 'POST')=>{
      const response=await fetch(host.url+'/api/'+route,{method,headers:{authorization:'Bearer '+host.token,'content-type':'application/json'},body:body===undefined ? undefined : JSON.stringify(body)});
      const value=await response.json();expect(response.ok,JSON.stringify(value)).toBe(true);return value;
    };
    const author=await api('workflows',{id:'vm_draft',name:'VM draft'});
    const live=host.sessions.get(author.id)!;expect(live.options.tools).toEqual(['bash']);expect(live.options.sandbox).toBe(true);expect(live.options.network).toBe(true);expect(live.options.allowPreviews).toBe(true);
    expect(live.executionEnvironment).toMatchObject({kind:'agentvm',sandboxed:true});expect((await api(`sessions/${author.id}`)).capabilityReport).toContain('enabled in AgentVM');
    const source='workflow(_{name:"VM draft",goal:"run",inputs:[],outputs:[_{name:"Result",type:string}]}). run(Result) :- exec(bash(command:"printf VM_DRAFT_BASH",timeoutMs:30000),R),get_dict(exitCode,R,0),get_dict(stdout,R,Result).';
    const before=await api(`sessions/${author.id}/source`);await api(`sessions/${author.id}/source`,{source,expectedHash:before.spec.hash},'PUT');await api(`sessions/${author.id}/test`,{name:'VM draft',inputs:{}});
    let done=false;for(let n=0;n<240;n++){if(!(await api(`sessions/${author.id}`)).operation){done=true;break;}await new Promise(resolve=>setTimeout(resolve,250));}expect(done).toBe(true);
    const events=(await api(`events/history?sessionId=${author.id}`)).events;
    expect(events.filter((event:any)=>event.payload?.workflow?.name==='VM draft').at(-1)?.payload.workflow.result,JSON.stringify(events)).toMatchObject({ok:true,outputs:{Result:'VM_DRAFT_BASH'}});
  } finally {await server?.close();await fs.rm(root,{recursive:true,force:true});}
},120000);

it.skipIf(process.env.DC_TEST_AGENTVM !== '1').each([false,true])('serves a real VM app and revokes it on close/permanent Agent deletion (purge=%s)', async (permanent) => {
  const root = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-preview-vm-'));
  let server: Awaited<ReturnType<typeof startServe>> | undefined;
  try {
    const command = 'mkdir -p /tmp/dc-app; printf \'<h1 id="app">VM APP READY</h1><script src="/asset.js"></script>\' >/tmp/dc-app/index.html; printf \'document.body.dataset.appReady="yes"\' >/tmp/dc-app/asset.js; cd /tmp/dc-app; python3 -m http.server 34567 --bind 0.0.0.0 >/tmp/dc-app.log 2>&1 </dev/null &';
    const source = `shell(_{kind:agent,system:"No model needed.",host_tools:[bash],tools:[],workflows:[_{name:"Start app",goal:"start_app",inputs:[],outputs:[_{name:"Info",type:"string"}]}]}).
start_app(Info) :- exec(bash(command:${JSON.stringify(command)},timeoutMs:60000),_),exec(bash(previewPort:34567),R),json_text(R,A),atom_string(A,Info).`;
    await fs.writeFile(path.join(root, 'test.dml'), source);
    server = await startServe({ workspace: root, file: 'test.dml', port: 0, sandbox: true, network: true, allowPreviews: true,
      model: 'test', provider: 'openai', backend: { complete: async () => { throw new Error('No model expected'); } } });
    const host = server;
    const api = async (route: string, body?: unknown, method = body === undefined ? 'GET' : 'POST') => {
      const response = await fetch(host.url + '/api/' + route, { method,
        headers: { authorization: 'Bearer ' + host.token, ...(body === undefined ? {} : { 'content-type': 'application/json' }) }, body: body === undefined ? undefined : JSON.stringify(body) });
      const value = await response.json(); expect(response.ok, JSON.stringify(value)).toBe(true); return value;
    };
    expect(host.capabilities.network).toBe(true); expect(host.capabilities.appPreviews).toBe(true);
    const started = permanent ? {sessionId:(await api('sessions')).sessions[0].id} : await api('workflows/Start%20app/runs', { inputs: {} });
    const id = started.sessionId;
    if(permanent)await api(`sessions/${id}/operations`,{kind:'workflow',name:'Start app',inputs:{}});
    let apps: Array<{ port: number; origin: string }> = [];
    for (let n = 0; n < 240; n++) {
      apps = (await api(`sessions/${id}/previews`)).previews;
      if (apps.length) break;
      await new Promise(resolve => setTimeout(resolve, 250));
    }
    expect(apps).toHaveLength(1); expect(apps[0].port).toBe(34567);
    const launch = await api(`sessions/${id}/previews/34567/launch`, {});
    expect(new URL(launch.url).origin).not.toBe(host.url);
    const bootstrap = await fetch(launch.url, { redirect: 'manual' }); expect(bootstrap.status).toBe(303);
    const cookie = bootstrap.headers.get('set-cookie')!.split(';')[0];
    // Publishing is not app readiness: Python imports can take several seconds
    // in the emulator. Retry only these test-owned, read-only HTTP GET probes.
    let status = 0, html = '';
    for (let n = 0; n < 80; n++) {
      const page = await fetch(apps[0].origin, { headers: { cookie } }); status = page.status; html = await page.text();
      if (status === 200) break;
      await new Promise(resolve => setTimeout(resolve, 250));
    }
    expect(status, html).toBe(200); expect(html).toContain('VM APP READY');
    const asset = await fetch(apps[0].origin + '/asset.js', { headers: { cookie } }); expect(asset.status).toBe(200); expect(await asset.text()).toContain('appReady');
    expect((await fetch(apps[0].origin)).status).toBe(401);
    expect((await fetch(host.url)).headers.get('content-security-policy')).toContain('frame-src http://127.0.0.1:*');
    await api(`sessions/${id}${permanent ? '?purge=true' : ''}`, undefined, 'DELETE');
    await expect(fetch(apps[0].origin, { headers: { cookie } })).rejects.toThrow();
    if(permanent){expect((await api('sessions')).sessions).toEqual([]);await expect(fs.stat(path.join(host.stateDir,'sessions',id))).rejects.toMatchObject({code:'ENOENT'});}
  } finally { await server?.close(); await fs.rm(root, { recursive: true, force: true }); }
}, 120000);
