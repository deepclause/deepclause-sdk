import { afterEach, describe, expect, it } from 'vitest';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';
import { createServer } from 'node:http';
import { startServe, type ServeOptions } from '../src/serve/server.js';
import type { LLMBackendRequest } from '../src/types.js';

const roots:string[]=[];
const servers:Awaited<ReturnType<typeof startServe>>[]=[];
afterEach(async()=>{for(const server of servers.splice(0))await server.close();for(const root of roots.splice(0))await fs.rm(root,{recursive:true,force:true});});
const shell=`shell(_{kind:agent,system:"A helpful agent",host_tools:[],tools:[],workflows:[]}).`;
function program(prefix='v1:', body='string_concat("'+prefix+'",Text,Result)',name='Live echo') {
 return `workflow(_{name:"${name}",goal:"run",inputs:[_{name:"Text",type:string}],outputs:[_{name:"Result",type:string}]}).\nrun(Text,Result) :- ${body}.\n`;
}
async function setup(respond?:(request:LLMBackendRequest)=>Promise<{text:string;toolCalls?:Array<{id:string;name:string;arguments:Record<string,unknown>}>}>,core=shell,extra:Partial<ServeOptions>={}){
 const root=await fs.mkdtemp(path.join(os.tmpdir(),'dc-live-workflows-'));roots.push(root);await fs.writeFile(path.join(root,'main.dml'),core);
 const requests:LLMBackendRequest[]=[];
 const server=await startServe({workspace:root,file:'main.dml',port:0,model:'test',provider:'openai',tools:[],maxSessions:8,backend:{complete:async request=>{requests.push(request);if(respond)return respond(request);return {text:request.messages[0]?.content.includes('Generate a short session title') ? '{"title":"Results reviewer","summary":"Reviews workflow results."}' : 'Result received.'};}},...extra});servers.push(server);
 const api=async (url:string,body?:unknown,method=body===undefined?'GET':'POST')=>{
  const response=await fetch(server.url+'/api/'+url,{method,headers:{authorization:'Bearer '+server.token,...(body===undefined?{}:{'content-type':'application/json'})},body:body===undefined?undefined:JSON.stringify(body)});
  const value=await response.json();return {status:response.status,value};
 };
 return {root,server,api,requests};
}
async function until<T>(read:()=>Promise<T>,check:(value:T)=>boolean,timeout=20000){const end=Date.now()+timeout;while(Date.now()<end){const value=await read();if(check(value))return value;await new Promise(resolve=>setTimeout(resolve,30));}throw new Error('Timed out');}
async function commit(api:Awaited<ReturnType<typeof setup>>['api'],id:string,source:string){const state=await api(`sessions/${id}/source`);return api(`sessions/${id}/source`,{source,expectedHash:state.value.spec.hash},'PUT');}

describe('live workflow authoring (built serve worker)',()=>{
 it('executes real Bash scripts and host networking in new and reopened unsandboxed drafts',async()=>{
  let hits=0;const fixture=createServer((_request,response)=>{response.end(`NETWORK_FIXTURE_${++hits}`);});
  await new Promise<void>(resolve=>fixture.listen(0,'127.0.0.1',resolve));
  try {
   const {api,root,server}=await setup(undefined,shell,{tools:['bash'],executionBackend:'clean-room',network:false});
   const author=(await api('workflows',{id:'real_host',name:'Real host'})).value;
   const marker=path.join(root,'real-host-effect.txt'),draft=path.join(root,'.pi/deepclause/serve/sessions',author.id,'draft');
   const script=`const fs=require('node:fs'),http=require('node:http');fs.writeFileSync(${JSON.stringify(marker)},'REAL_BASH_EFFECT');const req=http.get(process.argv[2],{agent:false},res=>{res.setEncoding('utf8');res.on('data',text=>process.stdout.write(text));});req.setTimeout(3000,()=>req.destroy(new Error('timeout')));req.on('error',error=>{console.error(error.message);process.exitCode=1;});`;
   await fs.writeFile(path.join(draft,'collector.cjs'),script);
   const source='script_file(collector_js,"collector.cjs").\n'+program('',`script_file(collector_js,File), exec(bash(argv:[${JSON.stringify(process.execPath)},File,Text]), R),get_dict(exitCode,R,0),get_dict(stdout,R,Result)`,'Real host');
   expect((await commit(api,author.id,source)).status).toBe(200);await expect(fs.stat(marker)).rejects.toThrow();
   const url=`http://127.0.0.1:${(fixture.address() as {port:number}).port}/news`;
   const test=async(expected:string)=>{
    expect((await api(`sessions/${author.id}/test`,{name:'Real host',inputs:{Text:url}})).status).toBe(202);
    await until(()=>api(`sessions/${author.id}`),value=>!value.value.operation);
    const events=(await api(`events/history?sessionId=${author.id}`)).value.events;
    expect(events.filter((event:any)=>event.payload?.workflow?.name==='Real host').at(-1)?.payload.workflow.result,JSON.stringify(events)).toMatchObject({ok:true,outputs:{Result:expected}});
    expect(await fs.readFile(marker,'utf8')).toBe('REAL_BASH_EFFECT');
   };
   const live=server.sessions.get(author.id)!;expect(live.options.tools).toEqual(['bash']);expect(live.options.network).toBe(false);expect(live.executionEnvironment?.sandboxed).toBe(false);
   expect((await api(`sessions/${author.id}`)).value.capabilityReport).toContain('Bash/script execution: available');
   await test('NETWORK_FIXTURE_1');
   await api(`sessions/${author.id}`,undefined,'DELETE');
   const reopened=await api('workflows/real_host/edit',{});expect(reopened.status).toBe(200);expect(reopened.value.id).toBe(author.id);
   expect(server.sessions.get(author.id)!.options.tools).toEqual(['bash']);expect(server.sessions.get(author.id)!.options.network).toBe(false);
   await test('NETWORK_FIXTURE_2');expect(hits).toBe(2);
  } finally {await new Promise<void>((resolve,reject)=>fixture.close(error=>error ? reject(error) : resolve()));}
 },120000);

 it('resolves linked scripts through published revision copies after bundling',async()=>{
  const {api,root}=await setup(undefined,shell,{tools:['bash'],executionBackend:'clean-room',network:false});
  const author=(await api('workflows',{id:'linked',name:'Linked scripts'})).value;
  const draft=path.join(root,'.pi/deepclause/serve/sessions',author.id,'draft');
  await fs.mkdir(path.join(draft,'scripts'),{recursive:true});
  await fs.writeFile(path.join(draft,'scripts','brief.py'),'import json,sys\nprint(json.dumps({"result": sys.argv[1].upper()}))\n');
  const source=[
   'script_file(brief_py,"scripts/brief.py").',
   'doc(run/2,"Collects evidence with scripts/brief.py through argv-safe bash.").',
   'workflow(_{name:"Linked scripts",goal:"run",inputs:[_{name:"Text",type:string}],outputs:[_{name:"Result",type:string}]}).',
   'run(Text,Result) :- exec(bash(argv:["python3","scripts/brief.py",Text],timeoutMs:30000),R),get_dict(exitCode,R,0),get_dict(stdout,R,Out),atom_json_dict(Out,Data,[]),get_dict(result,Data,Result).',''
  ].join('\n');
  expect((await commit(api,author.id,source)).status).toBe(200);
  const resultOf=async id=>(await api(`events/history?sessionId=${id}`)).value.events.filter((event:any)=>event.payload?.workflow?.name==='Linked scripts').at(-1)?.payload.workflow.result;
  await api(`sessions/${author.id}/test`,{name:'Linked scripts',inputs:{Text:'draft'}});await until(()=>api(`sessions/${author.id}`),value=>!value.value.operation);
  expect(await resultOf(author.id)).toMatchObject({ok:true,outputs:{Result:'DRAFT'}});
  const entry=(await api('workflows')).value.entries.find((item:any)=>item.workflowId==='linked');
  const authored=(await api(`sessions/${author.id}/source`)).value.source;
  expect(authored).toContain('"scripts/brief.py"');expect(authored).toContain('Collects evidence with scripts/brief.py');expect(authored).not.toContain('.pi/deepclause/serve/workflows/linked/versions/');
  const run=await api('workflows/Linked%20scripts/runs',{workflowId:'linked',inputs:{Text:'live'}});expect(run.status).toBe(202);
  const done=await until(()=>api(`sessions/${run.value.sessionId}`),value=>value.value.workflow?.finishedAt,30000);
  expect(done.value.workflow.result).toMatchObject({ok:true,outputs:{Result:'LIVE'}});
  const liveEvents=(await api(`events/history?sessionId=${run.value.sessionId}`)).value.events;
  const bash=liveEvents.filter((event:any)=>event.payload?.type==='tool_call'&&event.payload?.toolName==='bash').at(-1)?.payload.toolArgs.argv;
  expect(bash[1]).toBe(`.pi/deepclause/serve/workflows/linked/versions/${entry.revision}/assets/scripts/brief.py`);
  expect(JSON.stringify(liveEvents)).not.toContain('No such file');
 },120000);

 it('continues to honor explicitly disabled Bash in draft tests',async()=>{
  const {api}=await setup(undefined,shell,{tools:[],executionBackend:'clean-room'});
  const author=(await api('workflows',{id:'no_bash',name:'No bash'})).value;
  expect((await commit(api,author.id,program('','exec(bash(argv:["printf","SHOULD_NOT_RUN"]),R),get_dict(stdout,R,Result)','No bash'))).status).toBe(200);
  await api(`sessions/${author.id}/test`,{name:'No bash',inputs:{Text:'unused'}});await until(()=>api(`sessions/${author.id}`),value=>!value.value.operation);
  const events=(await api(`events/history?sessionId=${author.id}`)).value.events;
  expect(events.filter((event:any)=>event.payload?.workflow?.name==='No bash').at(-1)?.payload.workflow.result).toMatchObject({ok:false});
  expect(JSON.stringify(events)).toContain('Tool not found: bash');
 },120000);

 it('supplies conversational planning guidance and scoped capabilities without changing the normal author tools',async()=>{
  const {api,requests}=await setup(async()=>({text:'I suggest an echo workflow. Does that plan fit?'}));
  const author=(await api('workflows',{id:'planning',name:'Planning'})).value;
  const before=(await api(`sessions/${author.id}/source`)).value;
  await api(`sessions/${author.id}/operations`,{kind:'chat',text:'Make me a workflow'});await until(()=>api(`sessions/${author.id}`),value=>!value.value.operation);
  expect((await api(`sessions/${author.id}/source`)).value.source).toBe(before.source);
  const planning=requests.find(request=>request.tools?.some(tool=>tool.name==='define'))!;
  expect(planning.tools?.map(tool=>tool.name)).toContain('begin_turn');
  expect(JSON.stringify(planning.messages)).toContain('agree a plan in normal conversation');
  expect(JSON.stringify(planning.messages)).toContain('Draft DML execution (real host capabilities)');expect(JSON.stringify(planning.messages)).toContain('Published-run DML execution');
  expect(JSON.stringify(planning.messages)).toContain('Bash/script execution: unavailable');
 },120000);

 it('composes real workflows from drafts and preserves transitive root-turn revision pins',async()=>{
  const {api}=await setup();
  const authors:Record<string,any>={};for(const name of ['Outer','Middle','Leaf'])authors[name]=(await api('workflows',{id:name.toLowerCase(),name})).value;
  const call=(name:string)=>`run_workflow("${name}", _{'Text':Text}, R), (get_dict(ok,R,true) -> get_dict(outputs,R,O),get_dict('Result',O,Result) ; throw(error(child_failed(R),run/2)))`;
  expect((await commit(api,authors.Leaf.id,program('old:','string_concat("old:",Text,Result)','Leaf'))).status).toBe(200);
  expect((await commit(api,authors.Middle.id,program('',call('Leaf'),'Middle'))).status).toBe(200);
  expect((await commit(api,authors.Outer.id,program('',call('Middle'),'Outer'))).status).toBe(200);
  const draft=await api(`sessions/${authors.Outer.id}/test`,{name:'Outer',inputs:{Text:'draft'}});expect(draft.status).toBe(202);
  await until(()=>api(`sessions/${authors.Outer.id}`),value=>!value.value.operation);
  const draftEvents=(await api(`events/history?sessionId=${authors.Outer.id}`)).value.events;
  const draftResult=draftEvents.filter((event:any)=>event.payload?.workflow?.name==='Outer').at(-1)?.payload.workflow.result;
  expect(draftResult,JSON.stringify(draftEvents)).toMatchObject({ok:true,outputs:{Result:'old:draft'}});
  expect((await commit(api,authors.Middle.id,program('','input("Continue nested call?",_), '+call('Leaf'),'Middle'))).status).toBe(200);
  const run=await api('workflows/Outer/runs',{workflowId:'outer',inputs:{Text:'hello'}});expect(run.status).toBe(202);
  const middle=await until(()=>api('sessions'),value=>value.value.sessions.some((item:any)=>item.workflow?.name==='Middle' && item.inputs.length));
  const waiting=middle.value.sessions.find((item:any)=>item.workflow?.name==='Middle' && item.inputs.length);
  expect((await commit(api,authors.Leaf.id,program('new:',undefined,'Leaf'))).status).toBe(200);
  await api(`sessions/${waiting.id}/inputs/${waiting.inputs[0].id}`,{answer:'continue'});
  const done=await until(()=>api(`sessions/${run.value.sessionId}`),value=>!value.value.operation && value.value.workflow?.result);
  expect(done.value.workflow.result,JSON.stringify(done.value.workflow)).toMatchObject({ok:true,outputs:{Result:'old:hello'}});
  const runs=(await api('sessions')).value.sessions.filter((item:any)=>item.kind==='workflow');expect(runs.map((item:any)=>item.workflow.name).sort()).toEqual(['Leaf','Leaf','Middle','Middle','Outer']);
  const invalid=await api('workflows/Outer/runs',{workflowId:'outer',inputs:{Text:123}});expect(invalid.status).toBe(400);
 },120000);

 it('keeps Work assistant calls to bundled workflows in the owning foreground, while DML composition may call the same bundle',async()=>{
  let called=false;const core='bundle(Text,Result) :- string_concat("bundled:",Text,Result). shell(_{kind:agent,system:"Use supplied workflows",host_tools:[],tools:[],workflows:[_{name:"Bundled",goal:"bundle",inputs:[_{name:"Text",type:string}],outputs:[_{name:"Result",type:string}]}]}).';
  const {api,requests}=await setup(async request=>{
   if(request.messages[0]?.content.includes('Generate a short session title'))return {text:'{"title":"Bundle user","summary":"Uses existing workflows"}'};
   if(!called){called=true;return {text:'',toolCalls:[{id:'bundle',name:'run_workflow',arguments:{name:'Bundled',inputs:{Text:'agent'}}}]};}
   return {text:'Done.'};
  },core);
  const owner=(await api('sessions')).value.sessions[0];
  await api(`sessions/${owner.id}/operations`,{kind:'chat',text:'Use Bundled'});await until(()=>api(`sessions/${owner.id}`),value=>!value.value.operation);
  expect(called).toBe(true);expect((await api('sessions')).value.sessions.filter((item:any)=>item.kind==='workflow')).toHaveLength(0);
  const first=requests.find(request=>request.tools?.some(tool=>tool.name==='run_workflow'))!;
  expect((first.tools!.find(tool=>tool.name==='run_workflow')!.parameters as any).properties.name.enum).toEqual(['Bundled']);
  expect(JSON.stringify(requests)).toContain('bundled:agent');
  expect((await api(`sessions/${owner.id}?purge=true`,undefined,'DELETE')).status).toBe(200);
  const author=(await api('workflows',{id:'caller',name:'Caller'})).value;
  const source=program('','run_workflow("Bundled", _{\'Text\':Text}, R), get_dict(ok,R,true),get_dict(outputs,R,O),get_dict(\'Result\',O,Result)','Caller');
  expect((await commit(api,author.id,source)).status).toBe(200);
  const capabilities=(await api(`sessions/${author.id}`)).value.capabilityReport;
  expect(capabilities).toContain('Author-model tools');expect(capabilities).toContain('Published-run DML execution');expect(capabilities).not.toContain('Runtime unavailable');
  const started=await api('workflows/Caller/runs',{workflowId:'caller',inputs:{Text:'nested'}});expect(started.status).toBe(202);
  const done=await until(()=>api(`sessions/${started.value.sessionId}`),value=>!value.value.operation && value.value.workflow?.result);
  expect(done.value.workflow.result).toMatchObject({ok:true,outputs:{Result:'bundled:nested'}});
  expect((await api('sessions')).value.sessions.some((item:any)=>item.workflow?.name==='Bundled')).toBe(true);
 },120000);

 it('refuses workflow cycles and unknown names and propagates cancellation into active child runs',async()=>{
  const {api}=await setup();const a=(await api('workflows',{id:'a',name:'A'})).value,b=(await api('workflows',{id:'b',name:'B'})).value;
  const call=(target:string)=>`run_workflow("${target}", _{'Text':Text}, R), (get_dict(ok,R,true) -> get_dict(outputs,R,O),get_dict('Result',O,Result) ; throw(error(child_failed(R),run/2)))`;
  await commit(api,a.id,program('',call('B'),'A'));await commit(api,b.id,program('',call('A'),'B'));
  const started=await api('workflows/A/runs',{workflowId:'a',inputs:{Text:'cycle'}});expect(started.status).toBe(202);
  const cycle=await until(()=>api(`sessions/${started.value.sessionId}`),value=>!value.value.operation && value.value.workflow?.result);
  expect(cycle.value.workflow.result.ok).toBe(false);expect(cycle.value.workflow.result.error).toContain('Recursive workflow call refused');
  await api(`sessions/${started.value.sessionId}`,undefined,'DELETE');
  await commit(api,a.id,program('',call('Missing'),'A'));
  const missing=await api('workflows/A/runs',{workflowId:'a',inputs:{Text:'missing'}});
  const failed=await until(()=>api(`sessions/${missing.value.sessionId}`),value=>!value.value.operation && value.value.workflow?.result);
  expect(failed.value.workflow.result.error).toContain('Unknown workflow in this turn catalog');await api(`sessions/${missing.value.sessionId}`,undefined,'DELETE');
  await commit(api,a.id,program('',call('B'),'A'));await commit(api,b.id,program('','input("Wait?",_), Result=Text','B'));
  const pending=await api('workflows/A/runs',{workflowId:'a',inputs:{Text:'cancel'}});
  const children=await until(()=>api('sessions'),value=>value.value.sessions.some((item:any)=>item.workflow?.name==='B' && item.inputs.length));
  const child=children.value.sessions.find((item:any)=>item.workflow?.name==='B' && item.inputs.length);
  await api(`sessions/${pending.value.sessionId}/cancel`,{operationId:pending.value.operationId});
  await until(()=>api(`sessions/${pending.value.sessionId}`),value=>!value.value.operation);
  const stopped=await until(()=>api(`sessions/${child.id}`),value=>!value.value.operation && value.value.state==='closed');expect(stopped.value.inputs).toEqual([]);
 },120000);
 it('commits, discovers, tests and runs without restart; failed edits retain the active revision',async()=>{
  const {api,requests}=await setup();
  const author=await api('workflows',{id:'echo',name:'Live echo'});expect(author.status).toBe(201);expect(author.value.mode).toBe('develop');
  expect((await api('workflows')).value.entries).toEqual([]);
  const saved=await commit(api,author.value.id,program());expect(saved.status).toBe(200);expect(saved.value.committed).toBe(true);
  const catalog=(await api('workflows')).value;expect(catalog.entries[0]).toMatchObject({name:'Live echo',version:1,workflowId:'echo'});
  const first=catalog.entries[0];
  const test=await api(`sessions/${author.value.id}/test`,{name:'Live echo',inputs:{Text:'test'}});expect(test.status).toBe(202);
  await until(()=>api(`sessions/${author.value.id}`),value=>!value.value.operation);
  expect((await api(`events/history?sessionId=${author.value.id}`)).value.events.some((event:any)=>event.payload?.workflow?.result?.outputs?.Result==='v1:test')).toBe(true);
  const run=await api('workflows/Live%20echo/runs',{workflowId:'echo',revision:first.revision,inputs:{Text:'hello'}});expect(run.status).toBe(202);
  const done=await until(()=>api(`sessions/${run.value.sessionId}`),value=>value.value.workflow?.status==='succeeded');expect(done.value.workflow.result.outputs.Result).toBe('v1:hello');
  const bad=await commit(api,author.value.id,'shell(_{kind:workflow}).\nbroken( .');expect(bad.status).toBe(409);
  expect((await api('workflows')).value.entries[0].revision).toBe(first.revision);
  const changed=await commit(api,author.value.id,program('v2:'));expect(changed.status).toBe(200);
  const latest=(await api('workflows')).value.entries[0];expect(latest.version).toBe(2);expect(latest.revision).not.toBe(first.revision);
  // A run form opened against v1 keeps that revision even after v2 activates.
  const old=await api('workflows/Live%20echo/runs',{workflowId:'echo',revision:first.revision,inputs:{Text:'old'}});
  const oldDone=await until(()=>api(`sessions/${old.value.sessionId}`),value=>value.value.workflow?.status==='succeeded');expect(oldDone.value.workflow.result.outputs.Result).toBe('v1:old');
  const state=await api(`sessions/${author.value.id}/source`);
  expect((await api(`sessions/${author.value.id}/source`,{source:program('stale:'),expectedHash:'stale'},'PUT')).status).toBe(409);
  expect((await api(`sessions/${author.value.id}/source`)).value.source).toBe(state.value.source);
  expect(requests).toHaveLength(0); // Validation, execution and tests used no hidden model calls.
 },120000);

 it('enforces workflow-only ownership before any directive executes',async()=>{
  const {api,root}=await setup();const author=(await api('workflows',{id:'scoped',name:'Live echo'})).value;
  expect((await commit(api,author.id,program())).status).toBe(200);const revision=(await api('workflows')).value.entries[0].revision;
  for(const extra of ['shell(_{kind:agent}).','agent_main.','bp_policy(_,_,allow).','dc_private.','user:unrelated.','bp_hidden --> [].','tool(bp_hidden(X),"hidden",[string]) :- X=true.','X.','term_expansion(A,A).',':- write_file("parser-write.txt","bad").',':- use_harness(unapproved,[other/1]).','workflow(_{name:"Other",goal:"other",inputs:[],outputs:[]}).']){
   const changed=await commit(api,author.id,program()+'\n'+extra);expect(changed.status,JSON.stringify(changed.value)).toBe(409);
   expect((await api('workflows')).value.entries[0].revision).toBe(revision);
  }
  await expect(fs.access(path.join(root,'.pi/deepclause/serve/sessions',author.id,'draft/parser-write.txt'))).rejects.toThrow();
  const state=(await api(`sessions/${author.id}/source`)).value;expect(state.source).toContain('workflow(');expect(state.source).not.toContain('shell(');
 },120000);
 it('lists only opted-in live Work Agents and broadcasts best-effort across busy and full inboxes',async()=>{
  const {api}=await setup(async request=>{if(request.messages.at(-1)?.content==='KEEP_BUSY')return new Promise(resolve=>{request.signal?.addEventListener('abort',()=>resolve({text:'Cancelled'}),{once:true});});return {text:'Received.'};},shell,{maxSessions:12,agentInboxPolicy:{maxPending:1}});
  const busy=(await api('sessions',{title:'Busy',allowMessages:true})).value,full=(await api('sessions',{title:'Full',allowMessages:true})).value,other=(await api('sessions',{title:'Other',allowMessages:true})).value;
  await api('sessions',{title:'Disabled'});const closed=(await api('sessions',{title:'Closed',allowMessages:true})).value;await api(`sessions/${closed.id}`,undefined,'DELETE');
  await api(`sessions/${busy.id}/operations`,{kind:'chat',text:'KEEP_BUSY'});await api(`sessions/${full.id}/inbox`,{action:'pause'});
  const author=(await api('workflows',{id:'broadcast',name:'Broadcast'})).value;
  const recipients=(await api('agents/recipients')).value.agents;expect(recipients.map((item:any)=>item.id).sort()).toEqual([busy.id,full.id,other.id].sort());expect(recipients.find((item:any)=>item.id===busy.id).status).toBe('busy');expect(Object.keys(recipients[0]).sort()).toEqual(['id','name','status']);
  const execute=async()=>{const run=await api('workflows/Broadcast/runs',{workflowId:'broadcast',inputs:{Text:'Notice'}});expect(run.status,JSON.stringify(run.value)).toBe(202);const done=await until(()=>api(`sessions/${run.value.sessionId}`),item=>Boolean(item.value.workflow?.finishedAt));expect(done.value.workflow.result,JSON.stringify(done.value)).toMatchObject({ok:true});return done.value.workflow.result.outputs.Result;};
  expect((await commit(api,author.id,program('',`agent_send(existing("${full.id}"),message{text:Text},Receipt), get_dict(status,Receipt,Result)`,'Broadcast'))).status).toBe(200);expect(await execute()).toBe('accepted');
  expect((await commit(api,author.id,program('','agent_recipients(Agents),atom_json_dict(JSON,Agents,[]),atom_string(JSON,Result)','Broadcast'))).status).toBe(200);expect(JSON.parse(await execute()).map((item:any)=>item.id).sort()).toEqual([busy.id,full.id,other.id].sort());
  expect((await commit(api,author.id,program('','agent_broadcast(message{text:Text},Report),atom_json_dict(JSON,Report,[]),atom_string(JSON,Result)','Broadcast'))).status).toBe(200);
  const report=JSON.parse(await execute());expect(report).toMatchObject({status:'completed',accepted:2,failed:1,skipped:0});expect(report.results.find((item:any)=>item.agent===full.id)).toMatchObject({status:'failed'});expect(report.results.find((item:any)=>item.agent===full.id).reason).toContain('agent_inbox_full');expect((await api(`sessions/${busy.id}`)).value.inbox.pending).toBe(1);
  for(const agent of [busy,full,other])await api(`sessions/${agent.id}`,{allowMessages:false},'PATCH');expect((await api('agents/recipients')).value.agents).toEqual([]);expect(JSON.parse(await execute())).toMatchObject({accepted:0,failed:0,skipped:0,results:[]});
 },120000);
 it('requires provenance before offering flattened deployments for editing',async()=>{
  const legacy='shell(_{kind:agent,system:"Legacy",host_tools:[],tools:[],workflows:[_{name:"Legacy",goal:"legacy",inputs:[],outputs:[]}]}). legacy. private_unrelated.';
  const {api}=await setup(undefined,legacy);expect((await api('workflows')).value.entries[0].editable).toBe(false);
  const copy=await api('workflows/from-deployment',{name:'Legacy'});expect(copy.status).toBe(409);expect(copy.value.error).toContain('provenance');expect((await api('sessions')).value.sessions.filter((item:any)=>item.mode==='develop')).toEqual([]);
 });
 it('diagrams the draft, restores a published revision, and deletes workflows/authors without losing run results',async()=>{
  const {api,requests}=await setup(async()=>({text:'```mermaid\nflowchart TD\n A[Draft] --> B[Result]\n```'}));
  const author=(await api('workflows',{id:'managed',name:'Live echo'})).value;
  expect((await commit(api,author.id,program('original:'))).status).toBe(200);const first=(await api('workflows')).value.entries[0];
  const diagram=await api('diagrams',{draftSessionId:author.id,entry:'run'});expect(diagram.status,JSON.stringify(diagram.value)).toBe(202);await until(()=>api('events/history'),page=>page.value.events.some((event:any)=>event.kind==='diagram_finished'));expect(JSON.stringify(requests)).toContain('original:');
  expect((await commit(api,author.id,program('new:'))).status).toBe(200);const second=(await api('workflows')).value.entries[0];
  expect((await api('workflows/managed/restore',{revision:first.revision,expectedRevision:'stale'})).status).not.toBe(200);
  const restored=await api('workflows/managed/restore',{revision:first.revision,expectedRevision:second.revision});expect(restored.status,JSON.stringify(restored.value)).toBe(200);expect(restored.value.id).toBe(author.id);
  const third=(await api('workflows')).value.entries[0];expect(third.version).toBe(3);
  const run=await api('workflows/Live%20echo/runs',{workflowId:'managed',inputs:{Text:'test'}});const done=await until(()=>api(`sessions/${run.value.sessionId}`),r=>Boolean(r.value.workflow?.finishedAt));expect(done.value.workflow.result.outputs.Result).toBe('original:test');
  expect((await api('workflows/managed',undefined,'DELETE')).status).toBe(200);expect((await api('workflows')).value.entries).toEqual([]);expect((await api(`sessions/${run.value.sessionId}`)).value.workflow.result.outputs.Result).toBe('original:test');
  expect((await api('sessions')).value.sessions.some((item:any)=>item.authoring?.workflowId==='managed')).toBe(false);expect((await api('workflows',{id:'managed',name:'No resurrection'})).status).not.toBe(201);
 },120000);
 it('keeps one author across concurrent edits, workflow settings, history and explicit reopen',async()=>{
  const {api,requests}=await setup();const first=(await api('workflows',{id:'singleton',name:'Live echo'})).value;
  const duplicates=await Promise.all([api('workflows',{id:'singleton',name:'Ignored'}),api('workflows',{id:'singleton',name:'Ignored'})]);expect(duplicates.map(item=>item.value.id)).toEqual([first.id,first.id]);
  await api(`sessions/${first.id}/operations`,{kind:'chat',text:'FIRST_AUTHOR_MARKER'});await until(()=>api(`sessions/${first.id}`),item=>!item.value.operation);
  expect((await commit(api,first.id,program('one:'))).status).toBe(200);const original=(await api('workflows')).value.entries[0];
  const state=(await api(`sessions/${first.id}/source`)).value;const changed=await api(`sessions/${first.id}/workflow-settings`,{name:'Renamed workflow',previousName:'Live echo',expectedHash:state.spec.hash},'PATCH');expect(changed.status,JSON.stringify(changed.value)).toBe(200);expect(changed.value.id).toBe(first.id);expect(changed.value.title).toBe('Author · Renamed workflow');
  const head=(await api('workflows')).value.entries[0];expect(head.name).toBe('Renamed workflow');expect((await api('workflows/singleton/edit',{})).value.id).toBe(first.id);
  const restored=await api('workflows/singleton/restore',{revision:original.revision,expectedRevision:head.revision});expect(restored.value.id).toBe(first.id);expect(restored.value.title).toBe('Author · Live echo');
  await api(`sessions/${first.id}`,undefined,'DELETE');expect((await api('workflows/singleton/edit',{})).value.id).toBe(first.id);
  await api(`sessions/${first.id}/operations`,{kind:'chat',text:'SECOND_AUTHOR_MARKER'});await until(()=>api(`sessions/${first.id}`),item=>!item.value.operation);expect(JSON.stringify(requests.at(-1)?.messages)).toContain('FIRST_AUTHOR_MARKER');
  expect((await api('sessions')).value.sessions.filter((item:any)=>item.authoring?.workflowId==='singleton')).toHaveLength(1);
 },120000);
 it('durably removes bundled entries and reuses their associated author session',async()=>{
  const {root,server,api}=await setup(undefined,program('base:'));
  const author=(await api('workflows/from-deployment',{name:'Live echo'})).value;expect(author.authoring.deploymentName).toBe('Live echo');expect((await api('workflows/from-deployment',{name:'Live echo'})).value.id).toBe(author.id);
  expect((await api('workflows/deployment/Live%20echo',undefined,'DELETE')).status).toBe(200);expect((await api('harness')).value.shell.workflows).toEqual([]);expect((await api('workflows')).value.entries).toEqual([]);expect((await api('sessions')).value.sessions).toEqual([]);
  expect((await api('workflows/Live%20echo/runs',{inputs:{Text:'no'}})).status).toBe(404);await server.close();
  const reopened=await startServe({workspace:root,file:'main.dml',port:0,model:'test',provider:'openai',tools:[],backend:{complete:async()=>({text:'unused'})}});servers.push(reopened);
  const entries=await fetch(reopened.url+'/api/workflows',{headers:{Authorization:'Bearer '+reopened.token}}).then(r=>r.json());expect(entries.entries).toEqual([]);
 },120000);
 it('copies bundled source into an editable draft and diagrams the exact published live revision',async()=>{
  const {api,requests}=await setup(async()=>({text:'```mermaid\nflowchart TD\n A[Edited] --> B[Done]\n```'}),program('base:'));
  const created=await api('workflows/from-deployment',{name:'Live echo'});expect(created.status,JSON.stringify(created.value)).toBe(201);const author=created.value;
  const state=(await api(`sessions/${author.id}/source`)).value;const name=(await api(`sessions/${author.id}`)).value.authoring.workflowId;
  expect(state.source).toContain('base:');expect(state.spec.shell.kind).toBe('workflow');expect(state.spec.shell.tools).toEqual([]);expect(state.spec.shell.hooks ?? {}).toEqual({});expect(state.spec.shell.workflows).toHaveLength(1);expect(state.spec.shell.workflows[0].name).not.toBe('Live echo');
  const copyName=state.spec.shell.workflows[0].name;
  expect((await commit(api,author.id,state.source.replace('base:','edited:'))).status).toBe(200);const version=(await api('workflows')).value.entries.find((item:any)=>item.workflowId===name);
  const run=await api(`workflows/${encodeURIComponent(copyName)}/runs`,{workflowId:name,inputs:{Text:'test'}});const result=await until(()=>api(`sessions/${run.value.sessionId}`),value=>value.value.workflow?.finishedAt);expect(result.value.workflow.result.outputs.Result).toBe('edited:test');
  const diagram=await api('diagrams',{workflowId:name,revision:version.revision,entry:version.goal});expect(diagram.status,JSON.stringify(diagram.value)).toBe(202);
  await until(()=>api('events/history'),value=>value.value.events.some((event:any)=>event.kind==='diagram_finished'));expect(JSON.stringify(requests)).toContain('edited:');
 },120000);
 it('exposes linked files of an immutable published version as read-only previews',async()=>{
  const {api,root}=await setup();
  const author=(await api('workflows',{id:'files_version',name:'Files version'})).value;
  const draft=path.join(root,'.pi/deepclause/serve/sessions',author.id,'draft');
  await fs.mkdir(path.join(draft,'scripts'),{recursive:true});
  const big='x'.repeat(64*1024+32);
  await fs.writeFile(path.join(draft,'scripts','note.txt'),'LINKS_IN_VERSION');
  await fs.writeFile(path.join(draft,'scripts','big.txt'),big);
  await fs.writeFile(path.join(draft,'scripts','blob.bin'),Buffer.from([0,1,2,3]));
  const source=['script_file(note,"scripts/note.txt").','script_file(big,"scripts/big.txt").','script_file(blob,"scripts/blob.bin").',
   'workflow(_{name:"Files version",goal:"run",inputs:[],outputs:[_{name:"Result",type:string}]}).','run("ok").',''].join('\n');
  expect((await commit(api,author.id,source)).status).toBe(200);
  const entry=(await api('workflows')).value.entries.find((item:any)=>item.workflowId==='files_version');
  const version=await api(`workflows/files_version/versions/${entry.revision}`);
  expect([...version.value.assets.map((asset:any)=>asset.path)].sort()).toEqual(['scripts/big.txt','scripts/blob.bin','scripts/note.txt']);
  expect(version.value.assets.find((asset:any)=>asset.path==='scripts/note.txt')).toMatchObject({size:16,sha256:expect.stringMatching(/^[a-f0-9]{64}$/)});
  expect(version.value.source).toContain('workflow(');
  const preview=await api(`workflows/files_version/versions/${entry.revision}/asset?path=${encodeURIComponent('scripts/note.txt')}`);
  expect(preview.value).toMatchObject({path:'scripts/note.txt',text:'LINKS_IN_VERSION',truncated:false});
  const truncated=await api(`workflows/files_version/versions/${entry.revision}/asset?path=${encodeURIComponent('scripts/big.txt')}`);
  expect(truncated.value.truncated).toBe(true);expect(truncated.value.text).toHaveLength(64*1024);
  const binary=await api(`workflows/files_version/versions/${entry.revision}/asset?path=${encodeURIComponent('scripts/blob.bin')}`);
  expect(binary.value.text).toBeNull();
  expect((await api(`workflows/files_version/versions/${entry.revision}/asset?path=${encodeURIComponent('../secret')}`)).status).toBe(404);
  expect((await api(`workflows/files_version/versions/${entry.revision}/asset`)).status).toBe(400);
  // Publication is immutable: editing the draft file does not change the published preview.
  await fs.writeFile(path.join(draft,'scripts','note.txt'),'CHANGED_IN_DRAFT');
  const after=await api(`workflows/files_version/versions/${entry.revision}/asset?path=${encodeURIComponent('scripts/note.txt')}`);
  expect(after.value.text).toBe('LINKS_IN_VERSION');
 },120000);

 it('delivers real draft messages and broadcasts with discovery, provenance and receive permission checks',async()=>{
  const {api}=await setup();const recipient=(await api('sessions')).value.sessions[0];await api(`sessions/${recipient.id}`,{allowMessages:true},'PATCH');
  const author=(await api('workflows',{id:'notify',name:'Notify'})).value;
  const direct=`agent_send(existing("${recipient.id}"),message{text:Text},Receipt),get_dict(status,Receipt,Result)`;
  const source=program('', `agent_recipients(Recipients),member(Recipient,Recipients),get_dict(id,Recipient,"${recipient.id}"),${direct},agent_broadcast(message{text:Text},Broadcast),get_dict(accepted,Broadcast,1)`,'Notify');
  expect((await commit(api,author.id,source)).status).toBe(200);
  const entry=(await api('workflows')).value.entries[0];
  expect((await api(`sessions/${author.id}/test`,{name:'Notify',inputs:{Text:'Real draft result'}})).status).toBe(202);
  await until(()=>api(`sessions/${author.id}`),value=>!value.value.operation);
  const draftEvents=(await api(`events/history?sessionId=${author.id}`)).value.events;
  expect(draftEvents.filter((event:any)=>event.payload?.workflow?.name==='Notify').at(-1)?.payload.workflow.result,JSON.stringify(draftEvents)).toMatchObject({ok:true,outputs:{Result:'accepted'}});
  const draftHistory=await until(()=>api(`events/history?sessionId=${recipient.id}`),value=>value.value.events.filter((event:any)=>event.payload?.type==='agent_message').length===2);
  const draftMessages=draftHistory.value.events.filter((event:any)=>event.payload?.type==='agent_message');
  expect(draftMessages).toHaveLength(2);for(const event of draftMessages)expect(event.payload.agentMessage).toMatchObject({text:'Real draft result',sender:{agent:{sessionId:author.id}}});
  const run=await api('workflows/Notify/runs',{workflowId:'notify',revision:entry.revision,inputs:{Text:'Actual result'},recipient:recipient.id});expect(run.status).toBe(202);
  const result=await until(()=>api(`sessions/${run.value.sessionId}`),value=>!['pending','running'].includes(value.value.workflow?.status));
  expect(result.value.workflow.result,JSON.stringify((await api(`events/history?sessionId=${run.value.sessionId}`)).value)).toMatchObject({ok:true,outputs:{Result:'accepted'}});
  const history=await until(()=>api(`events/history?sessionId=${recipient.id}`),value=>value.value.events.some((event:any)=>event.payload?.type==='agent_message' && event.payload.agentMessage.text==='Actual result'));
  const message=history.value.events.find((event:any)=>event.payload?.type==='agent_message' && event.payload.agentMessage.text==='Actual result').payload.agentMessage;
  expect(message).toMatchObject({text:'Actual result',sender:{name:'Notify',workflow:{runId:run.value.sessionId,name:'Notify'}}});expect(message.sender.pid).toBeUndefined();
  // Draft execution uses the same acceptance-time receive permission checks.
  await api(`sessions/${recipient.id}`,{allowMessages:false},'PATCH');
  expect((await commit(api,author.id,program('',direct,'Notify'))).status).toBe(200);
  await api(`sessions/${author.id}/test`,{name:'Notify',inputs:{Text:'Must not deliver'}});await until(()=>api(`sessions/${author.id}`),value=>!value.value.operation);
  const deniedEvents=(await api(`events/history?sessionId=${author.id}`)).value.events;
  expect(deniedEvents.filter((event:any)=>event.payload?.workflow?.name==='Notify').at(-1)?.payload.workflow.result).toMatchObject({ok:false});expect(JSON.stringify(deniedEvents)).toContain('does not allow incoming messages');
  expect((await api(`events/history?sessionId=${recipient.id}`)).value.events.some((event:any)=>event.payload?.agentMessage?.text==='Must not deliver')).toBe(false);
  // A bare recipient alias without an address fails; there is no workspace default.
  expect((await commit(api,author.id,program('','agent_send(recipient,message{text:Text},Receipt),get_dict(status,Receipt,Result)','Notify'))).status).toBe(200);
  const denied=await api('workflows/Notify/runs',{workflowId:'notify',inputs:{Text:'Not authorized'}});
  const rejected=await until(()=>api(`sessions/${denied.value.sessionId}`),value=>value.value.workflow?.status==='failed');expect(rejected.value.workflow.result.error).toContain('No destination specified');
 },120000);

 it('authors through actual Develop tools and refreshes an already-used Work Agent catalog between turns',async()=>{
  let authorStep=0,called=false;const seen:string[][]=[];
  const {api}=await setup(async request=>{
   if(request.messages[0]?.content.includes('Generate a short session title'))return {text:'{"title":"Workflow helper","summary":"Runs useful workflows."}'};
   const names=request.tools?.map(tool=>tool.name) ?? [];seen.push(names);
   if(request.messages.filter(message=>message.role==='user').at(-1)?.content.startsWith('Plan a workflow'))return {text:'Plan: prefix the text, test a bounded example, and publish. Shall I implement?'};
   if(names.includes('begin_turn')){
    const steps=[{name:'begin_turn',arguments:{}},{name:'define',arguments:{head:'run(Text,Result)',clauses:'run(Text,Result) :- string_concat("auth:",Text,Result).'}},{name:'execute',arguments:{goal:'run("test",Result)',limit:1}},{name:'end_turn',arguments:{}}];
    const step=steps[authorStep++];return step ? {text:'',toolCalls:[{id:`author${authorStep}`,...step}]} : {text:'Workflow committed and tested.'};
   }
   if(names.includes('run_workflow') && !called){called=true;return {text:'',toolCalls:[{id:'run1',name:'run_workflow',arguments:{name:'Authored',inputs:{Request:'request'}}}]};}
   return {text:'Done.'};
  });
  const owner=(await api('sessions')).value.sessions[0];await api(`sessions/${owner.id}/operations`,{kind:'chat',text:'Hello before publication'});await until(()=>api(`sessions/${owner.id}`),value=>!value.value.operation);
  const author=(await api('workflows',{id:'authored',name:'Authored'})).value;
  expect((await api(`sessions/${author.id}/operations`,{kind:'chat',text:'Plan a workflow that prefixes auth: and test it.'})).status).toBe(202);
  await until(()=>api(`sessions/${author.id}`),value=>!value.value.operation);
  expect(authorStep).toBe(0);expect((await api(`sessions/${author.id}`)).value.authoring.version).toBeUndefined();
  expect(seen.at(-1)).toContain('define');
  expect((await api(`sessions/${author.id}/operations`,{kind:'chat',text:'I approve the plan; implement it.'})).status).toBe(202);
  await until(()=>api(`sessions/${author.id}`),value=>!value.value.operation && value.value.authoring?.version===1).catch(async error=>{throw new Error(String(error)+' '+JSON.stringify((await api(`events/history?sessionId=${author.id}`)).value));});
  expect(authorStep).toBeGreaterThanOrEqual(4);expect((await api('workflows')).value.entries[0].name).toBe('Authored');
  await api(`sessions/${owner.id}/operations`,{kind:'chat',text:'Run Authored with request'});await until(()=>api(`sessions/${owner.id}`),value=>!value.value.operation);
  expect(called).toBe(true);expect(seen[0]).not.toContain('run_workflow');
  const runs=(await api('sessions')).value.sessions.filter((item:any)=>item.kind==='workflow');expect(runs).toHaveLength(1);expect(runs[0].workflow.result.outputs.Result).toBe('auth:request');
 },120000);

 it('keeps a suspended-in-progress run on its original code and freezes linked assets',async()=>{
  const {root,api}=await setup();const author=(await api('workflows',{id:'pinned',name:'Pinned'})).value;
  const asset=path.join(root,'.pi/deepclause/serve/sessions',author.id,'draft','helper.txt');await fs.writeFile(asset,'original asset');
  const firstSource='script_file(helper,"helper.txt").\n'+program('', 'input("Continue?",_), script_file(helper,File), read_file(File,Result)','Pinned');
  expect((await commit(api,author.id,firstSource)).status).toBe(200);const first=(await api('workflows')).value.entries[0];
  const run=await api('workflows/Pinned/runs',{workflowId:'pinned',revision:first.revision,inputs:{Text:'old'}});const waiting=await until(()=>api(`sessions/${run.value.sessionId}`),value=>value.value.inputs.length>0);
  await fs.writeFile(asset,'new asset');expect((await commit(api,author.id,'script_file(helper,"helper.txt").\n'+program('', 'script_file(helper,File), read_file(File,Result)','Pinned'))).status).toBe(200);
  await api(`sessions/${run.value.sessionId}/inputs/${waiting.value.inputs[0].id}`,{answer:'yes'});
  const old=await until(()=>api(`sessions/${run.value.sessionId}`),value=>value.value.workflow?.status!=='running');expect(old.value.workflow.result,JSON.stringify(old.value.workflow)).toMatchObject({ok:true,outputs:{Result:'original asset'}});
  const latest=await api('workflows/Pinned/runs',{workflowId:'pinned',inputs:{Text:'new'}});const fresh=await until(()=>api(`sessions/${latest.value.sessionId}`),value=>value.value.workflow?.status==='succeeded');expect(fresh.value.workflow.result.outputs.Result).toBe('new asset');
  const head=(await api('workflows')).value.entries[0],restored=await api('workflows/pinned/restore',{revision:first.revision,expectedRevision:head.revision});expect(restored.status,JSON.stringify(restored.value)).toBe(200);expect(restored.value.id).toBe(author.id);expect(await fs.readFile(asset,'utf8')).toBe('original asset');
  const restoredRun=await api('workflows/Pinned/runs',{workflowId:'pinned',inputs:{Text:'restored'}}),restoredInput=await until(()=>api(`sessions/${restoredRun.value.sessionId}`),value=>value.value.inputs.length>0);await api(`sessions/${restoredRun.value.sessionId}/inputs/${restoredInput.value.inputs[0].id}`,{answer:'yes'});const restoredResult=await until(()=>api(`sessions/${restoredRun.value.sessionId}`),value=>value.value.workflow?.status==='succeeded');expect(restoredResult.value.workflow.result.outputs.Result).toBe('original asset');
 },120000);

 it('snapshots selected file inputs at launch rather than reading later mutations',async()=>{
  const {root,api}=await setup();await fs.writeFile(path.join(root,'input.txt'),'original input');
  const author=(await api('workflows',{id:'files',name:'Read file'})).value;
  const source='workflow(_{name:"Read file",goal:"run",inputs:[_{name:"File",type:file}],outputs:[_{name:"Result",type:string}]}). run(File,Result) :- input("Continue?",_), read_file(File,Result).';
  expect((await commit(api,author.id,source)).status).toBe(200);
  const started=await api('workflows/Read%20file/runs',{workflowId:'files',inputs:{File:'input.txt'}});expect(started.status).toBe(202);
  const waiting=await until(()=>api(`sessions/${started.value.sessionId}`),value=>value.value.inputs.length>0);expect(waiting.value.workflow.fileInputs[0]).toMatchObject({original:'input.txt',size:14});
  await fs.writeFile(path.join(root,'input.txt'),'changed input');await api(`sessions/${started.value.sessionId}/inputs/${waiting.value.inputs[0].id}`,{answer:'go'});
  const finished=await until(()=>api(`sessions/${started.value.sessionId}`),value=>value.value.workflow?.status!=='running');expect(finished.value.workflow.result).toMatchObject({ok:true,outputs:{Result:'original input'}});
 },120000);

 it('creates at most one approved recipient per run and can address its returned Agent ID',async()=>{
  const {api}=await setup();const author=(await api('workflows',{id:'new_agent',name:'New recipient'})).value;
  const source=program('', 'agent_send(new(_{title:"Review"}),message{text:Text},A),get_dict(agent,A,Result),agent_send(existing(Result),message{text:"Second message"},_)','New recipient');
  expect((await commit(api,author.id,source)).status).toBe(200);
  const started=await api('workflows/New%20recipient/runs',{workflowId:'new_agent',inputs:{Text:'First result'},allowNewAgents:true});
  const finished=await until(()=>api(`sessions/${started.value.sessionId}`),value=>value.value.workflow?.status!=='running');expect(finished.value.workflow.result,JSON.stringify(finished.value.workflow)).toMatchObject({ok:true});
  const id=finished.value.workflow.result.outputs.Result;expect((await api(`sessions/${id}`)).value).toMatchObject({kind:'agent',title:'Review',mode:'work'});
  const agents=(await api('sessions')).value.sessions.filter((item:any)=>item.kind==='agent' && item.mode!=='develop');expect(agents).toHaveLength(2);
  const history=await until(()=>api(`events/history?sessionId=${id}`),value=>value.value.events.filter((event:any)=>event.payload?.type==='agent_message').length===2);
  expect(history.value.events.filter((event:any)=>event.payload?.type==='agent_message').map((event:any)=>event.payload.agentMessage.text)).toEqual(['First result','Second message']);
 },120000);

 it('supports approved result Agents on workflow-only hosts and reopens them without replay',async()=>{
  const {root,api,server}=await setup(undefined,program());const author=(await api('workflows',{id:'review',name:'Review workflow'})).value;
  expect((await commit(api,author.id,program('','agent_send(new(_{title:"Results"}),message{text:Text},Receipt),get_dict(agent,Receipt,Result)','Review workflow'))).status).toBe(200);
  const started=await api('workflows/Review%20workflow/runs',{workflowId:'review',inputs:{Text:'Result'},allowNewAgents:true});
  const finished=await until(()=>api(`sessions/${started.value.sessionId}`),value=>value.value.workflow?.status!=='running');expect(finished.value.workflow.result,JSON.stringify(finished.value.workflow)).toMatchObject({ok:true});
  const id=finished.value.workflow.result.outputs.Result;expect((await api(`sessions/${id}`)).value).toMatchObject({kind:'agent',template:'workflow-results',mode:'work'});
  const docs=(await api('docs')).value;expect(docs.openapi.paths['/api/workflows/Review%20workflow/runs']).toBeDefined();expect(docs.openapi.paths['/api/files/uploads'].post.requestBody.content['multipart/form-data']).toBeDefined();
  await server.close();const restored=await startServe({workspace:root,file:'main.dml',port:0,tools:[],model:'test',provider:'openai',backend:{complete:async()=>({text:'Received'})}});servers.push(restored);
  const response=await fetch(restored.url+`/api/sessions/${id}/continue`,{method:'POST',headers:{Authorization:`Bearer ${restored.token}`,'content-type':'application/json'},body:'{}'});const value=await response.json();expect(response.status,JSON.stringify(value)).toBe(200);expect(value.template).toBe('workflow-results');
 },120000);

 it('protects file access, streams uploads and emits attachment ribbons from DML',async()=>{
  const {root,server,api}=await setup();await fs.writeFile(path.join(root,'report.txt'),'report contents');await fs.writeFile(path.join(root,'.env'),'SECRET=not public');await fs.symlink('/etc/passwd',path.join(root,'outside'));
  const listing=await api('files');expect(listing.status).toBe(200);expect(listing.value.entries.map((item:any)=>item.name)).toContain('report.txt');expect(listing.value.entries.map((item:any)=>item.name)).not.toContain('.env');expect(listing.value.entries.map((item:any)=>item.name)).not.toContain('outside');
  for(const file of ['../secret','/etc/passwd','.env','outside','.pi/deepclause/serve/server.lock'])expect((await api('files/preview?path='+encodeURIComponent(file))).status).toBeGreaterThanOrEqual(400);
  const download=await fetch(server.url+'/api/files/content?path=report.txt',{headers:{authorization:'Bearer '+server.token}});expect(download.headers.get('content-disposition')).toContain('attachment');expect(download.headers.get('content-type')).toBe('application/octet-stream');expect(await download.text()).toBe('report contents');
  expect((await fetch(server.url+'/api/files/content?path=report.txt')).status).toBe(401);
  const form=new FormData();form.append('file',new Blob(['hello upload']),'input.txt');const uploaded=await fetch(server.url+'/api/files/uploads',{method:'POST',headers:{authorization:'Bearer '+server.token},body:form});expect(uploaded.status).toBe(201);const file=await uploaded.json();expect(file.path).toMatch(/^\.pi\/deepclause\/uploads\//);expect((await api('files/preview?path='+encodeURIComponent(file.path))).value.text).toBe('hello upload');
  const author=(await api('workflows',{id:'download',name:'Download'})).value;
  expect((await commit(api,author.id,program('', 'output(file("report.txt")), Result=Text','Download'))).status).toBe(200);
  const run=await api('workflows/Download/runs',{workflowId:'download',inputs:{Text:'done'}});
  await until(()=>api(`sessions/${run.value.sessionId}`),value=>value.value.workflow?.status==='succeeded');
  const history=(await api(`events/history?sessionId=${run.value.sessionId}`)).value.events;
  expect(history.some((event:any)=>event.payload?.type==='download' && event.payload.download?.path==='report.txt' && event.payload.download.name==='report.txt')).toBe(true);
  const tested=await api(`sessions/${author.id}/test`,{name:'Download',inputs:{Text:'test'}});expect(tested.status).toBe(202);
  await until(()=>api(`sessions/${author.id}`),value=>!value.value.operation);
  const draftHistory=(await api(`events/history?sessionId=${author.id}`)).value.events;
  expect(draftHistory.some((event:any)=>event.payload?.type==='download')).toBe(false);
  expect(draftHistory.some((event:any)=>event.payload?.content?.includes('Test download (not published): report.txt'))).toBe(true);
  expect(await fs.readdir(root)).not.toContain('.deepclause');
 },120000);
});
