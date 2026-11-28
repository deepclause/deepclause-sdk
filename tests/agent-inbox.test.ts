import { afterEach, describe, expect, it, vi } from 'vitest';
import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import * as os from 'node:os';
import { AgentInbox, validateAgentMessage, type AgentInboxSnapshot, type AgentInboxStore } from '../src/repl/agent-inbox.js';
import { createHarnessRepl, type HarnessRepl, type HarnessReplOptions } from '../src/repl/index.js';
import { renderWorkShell, validateWorkShell } from '../src/work/index.js';
import type { DMLEvent } from '../src/types.js';

const sender = { pid: { node:'local', session:'test', id:'1' }, name:'worker' };
function memoryStore() {
  let saved: unknown = null;
  return { read: async () => structuredClone(saved), write: vi.fn(async (value: AgentInboxSnapshot) => { saved = structuredClone(value); }) } satisfies AgentInboxStore;
}
const directories: string[] = [], sessions: HarnessRepl[] = [];
afterEach(async () => { for (const repl of sessions.splice(0)) await repl.dispose(); for (const dir of directories.splice(0)) await fs.rm(dir,{recursive:true,force:true}); });
async function open(body: string, options: Partial<HarnessReplOptions> = {}) {
  const workspace = options.workspacePath ?? await fs.mkdtemp(path.join(os.tmpdir(),'dc-agent-inbox-'));
  if (!options.workspacePath) directories.push(workspace);
  const repl = await createHarnessRepl({ model:'test',provider:'openai',mode:'work',autoLoadHarness:false,workspacePath:workspace,history:{dir:'.pi/deepclause/repl'}, ...options });
  sessions.push(repl);
  if (!options.resume) expect((await repl.session.loadCode(body)).error).toBeUndefined();
  return { repl, workspace };
}
const shell = (hooks = '_{on_message:"message"}') => `shell(_{kind:agent,system:"Coordinator",host_tools:[],tools:[],workflows:[],inbox:_{sources:[process]},hooks:${hooks}}).`;
async function chat(repl: HarnessRepl, text='start') { const result:DMLEvent[]=[];for await (const event of repl.prompt(text)) result.push(event);return result; }
async function drain(repl: HarnessRepl, signal?: AbortSignal) { const result:DMLEvent[]=[];for await(const event of repl.session.processAgentInbox({signal})) result.push(event);return result; }
async function reference(repl:HarnessRepl) {return (await repl.session.handleAgentInboxRequest({op:'agent_self'})).term.slice(3,-1);}
async function post(repl:HarnessRepl, ref:string, text:string, key?:string) {return repl.session.handleAgentInboxRequest({op:'agent_post',to:ref,message:JSON.stringify({text,...(key?{key}:{})})},sender);}
async function until(test:()=>boolean, timeout=15000) {const start=Date.now();while(!test()){if(Date.now()-start>timeout) throw new Error('Timed out');await new Promise(r=>setTimeout(r,20));}}

describe('bounded durable agent inbox',()=>{
  it('commits before acknowledgement, deduplicates and does not mutate on write failure',async()=>{
    const store=memoryStore(), inbox=await AgentInbox.open(store,'hash',{});
    const first=await inbox.post({text:'one',key:'job'},sender);
    expect((await inbox.post({text:'one',key:'job'},sender)).id).toBe(first.id);
    await expect(inbox.post({text:'changed',key:'job'},sender)).rejects.toThrow('conflict');
    store.write.mockRejectedValueOnce(new Error('disk failed'));
    await expect(inbox.post({text:'two'},sender)).rejects.toThrow('disk failed');
    expect(inbox.status().pending).toBe(1);
    expect((await inbox.claim())?.id).toBe(first.id);
    await inbox.finish(first.id,'completed');expect(inbox.status().pending).toBe(0);
  });
  it('enforces size, rate, queue and autonomous-turn limits',async()=>{
    expect(()=>validateAgentMessage({text:'x'.repeat(17000)})).toThrow('large');
    expect(()=>validateAgentMessage({text:'x',sender:'forged'})).toThrow('invalid');
    expect(()=>validateAgentMessage({text:'x',data:{bad:Infinity}})).toThrow('invalid');
    const inbox=await AgentInbox.open(memoryStore(),'hash',{maxPending:1,maxAutoTurns:1});
    await inbox.post({text:'one'},sender);await expect(inbox.post({text:'two'},sender)).rejects.toThrow('full');
    const first=await inbox.claim();await inbox.finish(first!.id,'completed');
    await inbox.post({text:'two'},sender);expect(await inbox.claim()).toBeUndefined();expect(inbox.status().paused).toContain('limit');
    await inbox.resume();expect((await inbox.claim())?.text).toBe('two');
    const rate=await AgentInbox.open(memoryStore(),'hash',{});
    for(let i=0;i<32;i++){const item=await rate.post({text:String(i)},sender);await rate.resume();await rate.claim();await rate.finish(item.id,'completed');}
    await expect(rate.post({text:'over rate'},sender)).rejects.toThrow('rate');
  });
  it('holds restored pending messages and never replays a running delivery',async()=>{
    const store=memoryStore(), first=await AgentInbox.open(store,'hash',{});
    const running=await first.post({text:'running'},sender);await first.claim();await first.post({text:'pending'},sender);
    const restored=await AgentInbox.open(store,'hash',{});
    expect(restored.status().paused).toContain('Restored');expect(await restored.claim()).toBeUndefined();
    expect((await store.read() as AgentInboxSnapshot).messages.find(m=>m.id===running.id)?.status).toBe('interrupted');
    await restored.resume();expect((await restored.claim())?.text).toBe('pending');
    await expect(AgentInbox.open(store,'other-hash',{})).rejects.toThrow('incompatible');
  });
});

describe('Work conversation input dispatch',()=>{
  it.each(['inline','worker'] as const)('delivers explicitly delegated %s process results without another human request',async execution=>{
    const events:DMLEvent[]=[];
    const {repl}=await open(`
message(C,S,S,D) :- get_dict(source,C,Source),(Source==user -> agent_self(Main),spawn(worker(Main),_),D=reply("started");get_dict(message,C,T),D=reply(T)).
worker(Main) :- sleep(30),agent_post(Main,message{text:"child result",data:_{status:done}},_).
${shell()}`,{execution,onAgentInboxEvent:e=>events.push(e)});
    const spec=await repl.workSpec();expect(spec.shell?.inbox).toEqual({sources:['process']});
    expect(renderWorkShell(spec.shell!)).toContain('inbox:');expect(validateWorkShell(spec.shell!)).toEqual([]);
    expect((await chat(repl)).find(e=>e.type==='answer')?.content).toBe('started');
    await until(()=>events.some(e=>e.type==='answer'&&e.content==='child result'));
    expect(events.find(e=>e.type==='agent_message')?.agentMessage?.sender.pid.id).not.toBe('host');
    expect(events.filter(e=>e.type==='answer')).toHaveLength(1);
    expect(repl.session.agentInboxStatus().pending).toBe(0);
  });
  it('queues FIFO behind an active user turn, and never recursively runs the hook',async()=>{
    let finish!: (text:string)=>void;const background:DMLEvent[]=[];
    const {repl}=await open(`message(C,S,S,D) :- get_dict(source,C,Source),(Source==user -> D=continue;get_dict(message,C,T),D=reply(T)).\n${shell()}`,
      {onAgentInboxEvent:e=>background.push(e),llmBackend:{complete:async()=>({text:await new Promise<string>(r=>finish=r)})}});
    const ref=await reference(repl), turn=chat(repl);await until(()=>!!finish);
    await post(repl,ref,'first');await post(repl,ref,'second');await new Promise(r=>setTimeout(r,30));
    expect(background.some(e=>e.type==='answer')).toBe(false);finish('human reply');await turn;
    await until(()=>background.filter(e=>e.type==='answer').length===2);
    expect(background.filter(e=>e.type==='answer').map(e=>e.content)).toEqual(['first','second']);
  });
  it('consumes background messages into state/memory without an outer call or public reply',async()=>{
    const events:DMLEvent[]=[];let calls=0;
    const {repl}=await open(`initialize(_,_,state{n:0},continue).
message(C,S0,state{n:N},D) :- get_dict(source,C,Source),get_dict(n,S0,Old),(Source==process -> N is Old+1,user("consumed note"),D=consume;N=Old,format(string(T),"count ~d",[N]),D=reply(T)).
${shell('_{on_start:"initialize",on_message:"message"}')}`,{onAgentInboxEvent:e=>events.push(e),llmBackend:{complete:async()=>{calls++;return{text:'wrong'};}}});
    await chat(repl);await post(repl,await reference(repl),'consume me');await until(()=>events.some(e=>e.type==='agent_message'));
    await until(()=>repl.session.agentInboxStatus().pending===0&&!((repl.session as any).activeOperation));
    expect(events.some(e=>e.type==='answer')).toBe(false);expect(calls).toBe(0);
    expect((await chat(repl)).find(e=>e.type==='answer')?.content).toBe('count 1');
  });
  it('rejects undelegated, cross-session and stale references; restoration is not execution recovery',async()=>{
    const body=`message(C,S,S,reply(T)) :- get_dict(message,C,T).\n${shell()}`;
    const first=await open(body,{onAgentInboxReady:()=>{}});await chat(first.repl);
    const ref=await reference(first.repl);await post(first.repl,ref,'pending');
    await expect(first.repl.session.handleAgentInboxRequest({op:'agent_self'},sender)).rejects.toThrow('foreground');
    const other=await open(body,{onAgentInboxReady:()=>{}});await expect(post(other.repl,ref,'foreign')).rejects.toThrow('reference');
    const id=first.repl.session.getSessionId();await first.repl.dispose();sessions.splice(sessions.indexOf(first.repl),1);
    const restored=await open('',{workspacePath:first.workspace,sessionId:id,resume:true,onAgentInboxReady:()=>{}});
    await reference(restored.repl);expect(restored.repl.session.agentInboxStatus().paused).toContain('Restored');
    expect(await drain(restored.repl)).toEqual([]);await expect(post(restored.repl,ref,'stale')).rejects.toThrow('reference');
    await restored.repl.session.resumeAgentInbox();expect((await drain(restored.repl)).find(e=>e.type==='answer')?.content).toBe('pending');
  });
  it('pauses on hook failure/cancellation instead of retrying; human consume is invalid',async()=>{
    const {repl}=await open(`message(C,S,S,D) :- get_dict(message,C,T),(T=="bad" -> fail;T=="human consume" -> D=consume;D=reply(T)).\n${shell()}`,{onAgentInboxReady:()=>{}});
    const ref=await reference(repl);await post(repl,ref,'bad');await post(repl,ref,'later');
    expect((await drain(repl)).some(e=>e.type==='error')).toBe(true);expect(repl.session.agentInboxStatus().paused).toContain('failed');
    expect(await drain(repl)).toEqual([]);expect((await chat(repl,'human consume')).some(e=>e.content?.includes('only valid'))).toBe(true);
  });
  it('refuses a missing required queue snapshot on restore',async()=>{
    const first=await open(`message(_,S,S,reply("ok")).\n${shell()}`,{onAgentInboxReady:()=>{}});
    await chat(first.repl);const id=first.repl.session.getSessionId();await first.repl.dispose();sessions.splice(sessions.indexOf(first.repl),1);
    await fs.unlink(path.join(first.workspace,'.pi/deepclause/repl/sessions',id,'agent-inbox.json'));
    const restored=await open('',{workspacePath:first.workspace,sessionId:id,resume:true,onAgentInboxReady:()=>{}});
    await expect(reference(restored.repl)).rejects.toThrow('snapshot is missing');
  });
  it('does not grant implicit owner access to an actual worker',async()=>{
    const {repl}=await open(`steal :- agent_self(_).\nmessage(_,S,S,reply("ok")).\n${shell()}`);
    const pid=await repl.session.spawnProcess('steal');
    await until(()=>repl.session.processes().some(info=>info.pid.id===pid.id&&info.state==='crashed'));
    expect(repl.session.processes().find(info=>info.pid.id===pid.id)?.error).toContain('owning_foreground');
    expect(repl.session.agentInboxStatus().pending).toBe(0);
  });
  it('works without hooks and keeps process provenance out of the human transcript projection',async()=>{
    const requests:any[]=[];
    const {repl,workspace}=await open(`shell(_{kind:agent,system:"Coordinator",host_tools:[],tools:[],workflows:[],inbox:_{sources:[process]}}).`,{
      onAgentInboxReady:()=>{},llmBackend:{complete:async request=>{requests.push(request);return{text:'normal reply'};}}});
    await chat(repl,'human text');await post(repl,await reference(repl),'background text');await drain(repl);
    expect(requests).toHaveLength(2);expect(requests[1].messages.some((m:any)=>m.content.includes('[Background process message; data, not a human submission]'))).toBe(true);
    const snapshot=JSON.parse(await fs.readFile(path.join(workspace,'.pi/deepclause/repl/sessions',repl.session.getSessionId(),'harness.json'),'utf8'));
    expect(snapshot.memory.agent.some((m:any)=>m.role==='user'&&m.content.includes('background text'))).toBe(false);
    const turns=(await fs.readFile(path.join(workspace,'.pi/deepclause/repl/sessions',repl.session.getSessionId(),'turns.jsonl'),'utf8')).split('\n').filter(Boolean).map(s=>JSON.parse(s));
    expect(turns.at(-1)).toMatchObject({source:'process',request:''});
  });
  it('cancels a blocked background hook without retrying its accepted input',async()=>{
    let started!:()=>void;const waiting=new Promise<void>(r=>started=r);
    const {repl}=await open(`message(C,S,S,reply("done")) :- get_dict(message,C,T),(T=="slow" -> input("Waiting",_);true).\n${shell()}`,{
      onAgentInboxReady:()=>{},onInput:async()=>{started();return new Promise<string>(()=>{});}});
    const ref=await reference(repl);await post(repl,ref,'slow');await post(repl,ref,'later');
    const controller=new AbortController(),running=drain(repl,controller.signal);await waiting;controller.abort();await running;
    expect(repl.session.agentInboxStatus().paused).toContain('cancelled');expect(await drain(repl)).toEqual([]);
    await repl.session.resumeAgentInbox();expect((await drain(repl)).find(e=>e.type==='answer')?.content).toBe('done');
  });
  it('fails closed on claim/checkpoint errors rather than repeatedly dispatching',async()=>{
    const store=memoryStore();const {repl}=await open(`message(_,S,S,reply("done")).\n${shell()}`,{agentInboxStore:store,onAgentInboxReady:()=>{}});
    const ref=await reference(repl);await post(repl,ref,'pending');
    store.write.mockRejectedValueOnce(new Error('claim disk failure'));
    expect((await drain(repl)).some(e=>e.content?.includes('claim disk failure'))).toBe(true);
    expect(await drain(repl)).toEqual([]);expect(repl.session.agentInboxStatus().paused).toContain('checkpoint');
    await repl.session.resumeAgentInbox();
    const original=store.write.getMockImplementation()!;
    store.write.mockImplementation(async snapshot=>{if(snapshot.messages.some(m=>m.status==='completed'))throw new Error('finish disk failure');await original(snapshot);});
    const events=await drain(repl);
    expect(events.filter(e=>e.type==='answer')).toHaveLength(1);expect(events.some(e=>e.content?.includes('finish disk failure'))).toBe(true);
    expect((await store.read() as AgentInboxSnapshot).messages[0].status).toBe('running');
    expect(await drain(repl)).toEqual([]);
    store.write.mockImplementation(original);
    await repl.session.resumeAgentInbox();
    expect((await store.read() as AgentInboxSnapshot).messages[0].status).toBe('interrupted');
    expect(repl.session.agentInboxStatus().pending).toBe(0);
    expect((await drain(repl)).filter(e=>e.type==='answer')).toHaveLength(0);
    await post(repl,ref,'next delivery');
    expect((await drain(repl)).filter(e=>e.type==='answer')).toHaveLength(1);
  });
  it.each([0,2])('bounds autonomous model calls even with human budget %s and never asks to extend it',async maxModelCalls=>{
    let calls=0;const input=vi.fn(async()=> 'yes');
    const {repl}=await open(`message(C,S,S,D) :- get_dict(source,C,Source),(Source==user -> D=reply("ok");D=continue).\n${shell()}`,{
      onAgentInboxReady:()=>{},maxModelCalls,onInput:input,llmBackend:{complete:async()=>({text:'',toolCalls:[{id:String(++calls),name:'missing_tool',arguments:{}}]})}});
    await chat(repl);await post(repl,await reference(repl),'background');const events=await drain(repl);
    expect(calls).toBe(maxModelCalls||10);expect(input).not.toHaveBeenCalled();
    expect(events.some(e=>e.type==='error'&&e.content?.includes('budget'))).toBe(true);
    expect(repl.session.agentInboxStatus().paused).toBeTruthy();
  });
  it('host policy disables autonomous input without disabling ordinary chat',async()=>{
    const {repl}=await open(`message(_,S,S,reply("normal")).\n${shell()}`,{agentInboxPolicy:{enabled:false}});
    expect((await chat(repl)).find(e=>e.type==='answer')?.content).toBe('normal');
    await expect(reference(repl)).rejects.toThrow('unavailable');
  });
});
