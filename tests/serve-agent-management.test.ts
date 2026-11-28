import {afterEach,describe,it,expect} from 'vitest';
import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import * as os from 'node:os';
import {startServe} from '../src/serve/server.js';
import {AgentPreferences} from '../src/serve/agent-preferences.js';
import type {LLMBackendRequest} from '../src/types.js';
const roots:string[]=[],servers:Awaited<ReturnType<typeof startServe>>[]=[];
afterEach(async()=>{for(const server of servers.splice(0))await server.close();for(const root of roots.splice(0))await fs.rm(root,{recursive:true,force:true});});
async function until<T>(read:()=>Promise<T>,check:(value:T)=>boolean){const end=Date.now()+25000;while(Date.now()<end){const value=await read();if(check(value))return value;await new Promise(resolve=>setTimeout(resolve,30));}throw new Error('Timed out');}
const source='shell(_{kind:agent,system:"ORIGINAL_PERSONA",host_tools:[],tools:[_{name:"Send",goal:"notify",inputs:[_{name:"Target",type:string},_{name:"Text",type:string}],outputs:[_{name:"Receipt",type:string}]}],workflows:[_{name:"Notify",goal:"notify",inputs:[_{name:"Target",type:string},_{name:"Text",type:string}],outputs:[_{name:"Receipt",type:string}]}]}). notify(Target,Text,Receipt) :- (Target="alias" -> agent_send(recipient,message{text:Text},R) ; agent_send(existing(Target),message{text:Text},R)),get_dict(agent,R,Receipt).';
async function setup(){
 const root=await fs.mkdtemp(path.join(os.tmpdir(),'dc-agent-management-'));roots.push(root);await fs.writeFile(path.join(root,'main.dml'),source);const requests:LLMBackendRequest[]=[];let sent=false;
 const launch=async()=>{const server=await startServe({workspace:root,file:'main.dml',port:0,model:'test',provider:'openai',tools:[],maxSessions:12,backend:{complete:async request=>{requests.push(request);if(request.messages.some(item=>item.role==='user' && item.content==='BLOCK_FOR_DELETE'))return new Promise((_resolve,reject)=>{request.signal?.addEventListener('abort',()=>reject(new Error('Cancelled')),{once:true});});if(!sent && request.messages.some(item=>item.role==='user' && item.content==='SEND_TO_B')){sent=true;return {text:'',toolCalls:[{id:'forward',name:'Send',arguments:{Target:'B',Text:'peer message'}}]};}const text='Received';request.onText?.(text);return {text};}}});servers.push(server);
 const api=async(url:string,body?:unknown,method=body===undefined?'GET':'POST')=>{const response=await fetch(server.url+'/api/'+url,{method,headers:{Authorization:'Bearer '+server.token,...(body===undefined?{}:{'content-type':'application/json'})},body:body===undefined?undefined:JSON.stringify(body)});return {status:response.status,value:await response.json()};};return {server,api};};
 return {root,requests,launch,...await launch()};
}
async function run(api:Awaited<ReturnType<typeof setup>>['api'],target:string,text:string,extra:Record<string,unknown>={}){const started=await api('workflows/Notify/runs',{inputs:{Target:target,Text:text},...extra});expect(started.status,JSON.stringify(started.value)).toBe(202);const done=await until(()=>api(`sessions/${started.value.sessionId}`),value=>Boolean(value.value.workflow?.finishedAt));await api(`sessions/${started.value.sessionId}`,undefined,'DELETE');return done.value.workflow.result;}
describe('per-Agent incoming message permissions and management',()=>{
 it('seeds one idle Example Agent without granting incoming permission or creating duplicates on restart',async()=>{
  const {api,server,launch,requests}=await setup();const initial=(await api('sessions')).value.sessions;
  expect(initial).toHaveLength(1);expect(initial[0]).toMatchObject({title:'Example Agent',titleSource:'default',kind:'agent',allowMessages:false});expect(initial[0].additionalSystemPrompt).toContain('Review incoming workflow results');expect(requests).toHaveLength(0);
  const custom=(await api('sessions',{title:'My Agent',additionalSystemPrompt:'My instructions.',allowMessages:true})).value;
  await server.close();const restored=await launch();const saved=(await restored.api('sessions')).value.sessions;
  expect(saved.map((item:any)=>item.id).sort()).toEqual([initial[0].id,custom.id].sort());expect(saved.every((item:any)=>item.state!=='ready')).toBe(true);expect(saved.find((item:any)=>item.id===custom.id)).toMatchObject({additionalSystemPrompt:'My instructions.',allowMessages:true});expect(requests).toHaveLength(0);
 },120000);
 it('appends and updates instructions without replacing the harness prompt or tool policy',async()=>{
  const {api,requests,server,launch}=await setup();const created=await api('sessions',{title:'TestAgent',additionalSystemPrompt:'EXTRA_ONE',allowMessages:true});expect(created.status).toBe(201);const id=created.value.id;
  await api(`sessions/${id}/operations`,{kind:'chat',text:'Hello'});await until(()=>api(`sessions/${id}`),value=>!value.value.operation);
  const first=requests.find(item=>item.messages.some(message=>message.content==='Hello'))!;expect(first.messages.filter(item=>item.role==='system').map(item=>item.content).join('\n')).toContain('ORIGINAL_PERSONA');expect(first.messages[0].content).toContain('EXTRA_ONE');expect(first.tools?.some(tool=>tool.name==='bash')).toBe(false);
  expect((await api(`sessions/${id}`,{additionalSystemPrompt:'x'.repeat(16385)},'PATCH')).status).toBe(400);
  expect((await api(`sessions/${id}`,{title:'Renamed',additionalSystemPrompt:'EXTRA_TWO'},'PATCH')).status).toBe(200);
  await api(`sessions/${id}/operations`,{kind:'chat',text:'Again'});await until(()=>api(`sessions/${id}`),value=>!value.value.operation);
  const next=requests.find(item=>item.messages.some(message=>message.content==='Again'))!;expect(next.messages[0].content).toContain('EXTRA_TWO');expect(next.messages[0].content).not.toContain('EXTRA_ONE');expect((await api(`sessions/${id}`)).value.hash).toBe(created.value.hash);
  await server.close();const restored=await launch();expect((await restored.api(`sessions/${id}`,{additionalSystemPrompt:'EXTRA_THREE',allowMessages:false},'PATCH')).status).toBe(200);
  expect((await restored.api(`sessions/${id}/continue`,{})).status).toBe(200);expect((await restored.api(`sessions/${id}`)).value).toMatchObject({additionalSystemPrompt:'EXTRA_THREE',allowMessages:false});
 },120000);
 it('delivers to multiple independently enabled Agents without a run recipient and immediately enforces revocation',async()=>{
  const {api}=await setup();const a=(await api('sessions',{title:'A',allowMessages:true})).value,b=(await api('sessions',{title:'B',allowMessages:true})).value,c=(await api('sessions',{title:'C'})).value;
  expect(await run(api,'A','to A')).toMatchObject({ok:true,outputs:{Receipt:a.id}});expect(await run(api,b.id,'to B')).toMatchObject({ok:true,outputs:{Receipt:b.id}});
  const denied=await run(api,'C','blocked');expect(denied.ok).toBe(false);expect(denied.error).toContain('does not allow incoming messages');
  expect((await api(`sessions/${a.id}`,{allowMessages:false},'PATCH')).status).toBe(200);expect((await run(api,a.id,'revoked')).ok).toBe(false);expect((await run(api,'B','still enabled')).ok).toBe(true);
  // A legacy routing alias neither restricts explicitly addressed enabled destinations nor grants permission.
  expect((await run(api,'B','explicit address wins',{recipient:a.id})).ok).toBe(true);expect((await run(api,'alias','cannot grant',{recipient:c.id})).ok).toBe(false);
  expect((await run(api,'alias','no fallback')).error).toContain('No destination specified');
  await api('sessions',{title:'B',allowMessages:true});expect((await run(api,'B','ambiguous')).error).toContain('ambiguous');expect((await run(api,b.id,'stable ID')).ok).toBe(true);
  expect((await api('agent-settings')).status).toBe(410);expect((await api('sessions',{title:'Old API',setAsRecipient:true})).status).toBe(400);
 },120000);
 it('supports Agent-to-Agent sends with truthful provenance and no fake human history',async()=>{
  const {api}=await setup();const a=(await api('sessions',{title:'A'})).value,b=(await api('sessions',{title:'B',allowMessages:true})).value;
  await api(`sessions/${a.id}/operations`,{kind:'chat',text:'SEND_TO_B'});await until(()=>api(`sessions/${a.id}`),value=>!value.value.operation);
  const history=await until(()=>api(`events/history?sessionId=${b.id}`),value=>value.value.events.some((event:any)=>event.payload?.type==='agent_message'));
  const message=history.value.events.find((event:any)=>event.payload?.type==='agent_message').payload.agentMessage;expect(message).toMatchObject({text:'peer message',sender:{name:'A',agent:{sessionId:a.id}}});expect(message.sender.workflow).toBeUndefined();expect(message.sender.pid).toBeUndefined();
  const finished=await until(()=>api(`sessions/${b.id}`),value=>!value.value.operation && value.value.inbox?.pending===0);expect(finished.value.allowMessages).toBe(true);
  expect((await api(`events/history?sessionId=${b.id}`)).value.events.filter((event:any)=>event.kind==='operation_started' && event.payload.kind==='chat')).toEqual([]);
 },120000);
 it('keeps schedule aliases pinned and pauses future occurrences when their addressed Agent is deleted',async()=>{
  const {api}=await setup();const a=(await api('sessions',{title:'A',allowMessages:true})).value;
  const schedule=(await api('schedules',{name:'Notify',recipient:a.id,inputs:{Target:'alias',Text:'scheduled'},when:{everySeconds:3600},maxRuns:2})).value;expect(schedule.recipient).toBe(a.id);
  await api(`schedules/${schedule.id}`,{enabled:true},'PATCH');expect((await api(`sessions/${a.id}?purge=true`,undefined,'DELETE')).status).toBe(200);expect((await api('schedules')).value.schedules[0]).toMatchObject({enabled:false,recipient:a.id});
 },120000);
 it('serializes concurrent purges and removes shared diagrams only after the final owner is deleted',async()=>{
  const {root,api,server}=await setup();const agents=[];for(const title of ['A','B','C'])agents.push((await api('sessions',{title})).value);
  const artifact='d_'+'a'.repeat(32),file=path.join(root,'.pi/deepclause/serve/diagrams',artifact+'.json');await fs.mkdir(path.dirname(file),{recursive:true});await fs.writeFile(file,'{"private":"diagram"}');
  for(const agent of agents)server.journal.append({sessionId:agent.id,kind:'diagram_finished',payload:{artifactId:artifact}});await server.journal.flush();
  expect((await api(`sessions/${agents[0].id}?purge=true`,undefined,'DELETE')).status).toBe(200);expect((await fs.stat(file)).isFile()).toBe(true);
  expect((await Promise.all(agents.slice(1).map(agent=>api(`sessions/${agent.id}?purge=true`,undefined,'DELETE')))).map(result=>result.status)).toEqual([200,200]);await expect(fs.stat(file)).rejects.toMatchObject({code:'ENOENT'});
 },120000);
 it('erases active/saved Agent data, resumes interrupted erasure and never resurrects deleted Agents',async()=>{
  const {root,api,requests,server,launch}=await setup();const a=(await api('sessions',{title:'Erase',additionalSystemPrompt:'PRIVATE_INSTRUCTION',allowMessages:true})).value;
  await api(`sessions/${a.id}/operations`,{kind:'chat',text:'BLOCK_FOR_DELETE'});await until(async()=>requests,value=>value.some(item=>item.messages.some(message=>message.content==='BLOCK_FOR_DELETE')));
  expect((await api(`sessions/${a.id}?purge=true`,undefined,'DELETE')).value).toMatchObject({deleted:true,id:a.id});expect((await api(`sessions/${a.id}/continue`,{})).status).toBe(404);
  await expect(fs.stat(path.join(root,'.pi/deepclause/serve/sessions',a.id))).rejects.toMatchObject({code:'ENOENT'});const journal=await fs.readFile(path.join(root,'.pi/deepclause/serve/events.jsonl'),'utf8');expect(journal).not.toContain('PRIVATE_INSTRUCTION');expect(journal).not.toContain('BLOCK_FOR_DELETE');
  const initial=(await api('sessions')).value.sessions.find((item:any)=>item.kind==='agent');await api(`sessions/${initial.id}?purge=true`,undefined,'DELETE');
  const c=(await api('sessions',{title:'Interrupted deletion'})).value;await server.close();const prefs=new AgentPreferences(path.join(root,'.pi/deepclause/serve/agents.json'));await prefs.open();await prefs.markDeleted(c.id);
  const restored=await launch();expect((await restored.api('sessions')).value.sessions.filter((item:any)=>item.kind==='agent')).toEqual([]);await expect(fs.stat(path.join(root,'.pi/deepclause/serve/sessions',c.id))).rejects.toMatchObject({code:'ENOENT'});
 },120000);
});
