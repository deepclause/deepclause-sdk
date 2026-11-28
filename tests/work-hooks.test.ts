import { afterEach, describe, expect, it, vi } from 'vitest';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';
import { createHarnessRepl, type HarnessRepl, type HarnessReplOptions } from '../src/repl/index.js';
import { HookMemoryBridge } from '../src/repl/work-hooks.js';
import { HistoryStore } from '../src/repl/history.js';
import { renderWorkShell, validateWorkShell } from '../src/work/index.js';
import type { DMLEvent, LLMBackendMessage, LLMBackendRequest } from '../src/types.js';

const shell = (hooks = '_{on_start:"initialize",on_message:"message"}') => `shell(_{kind:agent,system:"Original persona",welcome:"Ready",host_tools:[],tools:[],workflows:[],hooks:${hooks}}).`;
const initialize = 'initialize(_,_,state{turns:0},continue) :- system("Hook system rule").';
const sessions: HarnessRepl[] = []; const directories: string[] = [];
afterEach(async () => { vi.restoreAllMocks(); for (const session of sessions.splice(0)) await session.dispose(); for (const dir of directories.splice(0)) await fs.rm(dir, { recursive:true, force:true }); });
async function open(source: string, options: Partial<HarnessReplOptions> = {}) {
  const workspace = options.workspacePath ?? await fs.mkdtemp(path.join(os.tmpdir(), 'dc-hooks-'));
  if (!options.workspacePath) directories.push(workspace);
  const repl = await createHarnessRepl({ model:'test',provider:'openai',workspacePath:workspace,mode:'work',autoLoadHarness:false, ...options }); sessions.push(repl);
  if (!options.resume) expect((await repl.session.loadCode(source)).error).toBeUndefined();
  return { repl, workspace };
}
async function chat(repl: HarnessRepl, text = 'hello', signal?: AbortSignal) { const events: DMLEvent[]=[]; for await (const event of repl.prompt(text, {signal})) events.push(event); return events; }
const errors = (events:DMLEvent[]) => events.filter(event=>event.type==='error').map(event=>event.content);

describe('Work agent hooks', () => {
  it('runs initialization lazily and replies with explicit state, with no outer model call', async () => {
    let calls=0;
    const {repl} = await open(`${initialize}
message(C,S0,state{turns:N},reply(Reply)) :- get_dict(turns,S0,Old), N is Old+1, get_dict(message,C,Text), format(string(Reply),"~d:~s",[N,Text]).
${shell()}`, {llmBackend:{complete:async()=>{calls++;return {text:'must not run'};}}});
    const spec=await repl.workSpec(); expect(spec.shell?.hooks).toEqual({on_start:'initialize',on_message:'message'});
    expect(calls).toBe(0);
    const first=await chat(repl); expect(errors(first)).toEqual([]); expect(first.find(event=>event.type==='answer')?.content).toBe('1:hello');
    expect((await chat(repl,'again')).find(event=>event.type==='answer')?.content).toBe('2:again'); expect(calls).toBe(0);
  });

  it('commits system/user memory into the default assistant without duplicating the user request', async () => {
    const requests:LLMBackendRequest[]=[];
    const {repl}=await open(`${initialize}
message(_,S,S,continue) :- system("Added system instruction"), user("Harness note").
${shell()}`, {llmBackend:{complete:async request=>{requests.push(request);return {text:'outer reply'};}}});
    expect(errors(await chat(repl,'original user'))).toEqual([]);
    expect(requests).toHaveLength(1);
    expect(requests[0].messages.map(message=>message.content)).toEqual(expect.arrayContaining(['Original persona','Hook system rule','original user','Added system instruction','Harness note']));
    expect(requests[0].messages.filter(message=>message.content==='original user')).toHaveLength(1);
    expect(requests[0].messages[0].content).toContain('Work mode');
    expect(requests[0].tools).toEqual([]);
  });

  it('discards failed branch and fresh-memory changes, and clear_memory rebuilds only editable context', async () => {
    const requests:LLMBackendRequest[]=[];
    const {repl}=await open(`${initialize}
message(_,S,S,continue) :- (system("failed branch"),fail;true), with_fresh_memory(user("private scratch")), clear_memory, system("Replacement persona"), user("Rewritten effective request").
${shell()}`,{llmBackend:{complete:async request=>{requests.push(request);return {text:'reply'};}}});
    expect(errors(await chat(repl,'original transcript text'))).toEqual([]);
    expect(requests[0].messages.slice(1)).toEqual([{role:'system',content:'Replacement persona'},{role:'user',content:'Rewritten effective request'}]);
    expect(requests[0].messages[0].content).toContain('Work mode');
  });

  it('does not fall through or leak staged memory after hook failure', async () => {
    let calls=0;
    const {repl}=await open(`${initialize}
message(C,S,S,Decision) :- get_dict(message,C,Text), (Text=="bad" -> user("must not leak"),fail; Decision=reply("recovered")).
${shell()}`,{llmBackend:{complete:async()=>{calls++;return {text:'unsafe fallback'};}}});
    expect(errors(await chat(repl,'bad')).join()).toContain('must return one solution');
    expect((await chat(repl,'good')).find(event=>event.type==='answer')?.content).toBe('recovered'); expect(calls).toBe(0);
  });

  it('restores state and effective memory without rerunning initialization', async () => {
    const requests:LLMBackendRequest[]=[];
    const backend={complete:async(request:LLMBackendRequest)=>{requests.push(request);return {text:'normal reply'};}};
    const source=`${initialize}\nmessage(_,S0,state{turns:N},continue) :- get_dict(turns,S0,Old),N is Old+1,user("Turn counter: {N}").\n${shell()}`;
    const first=await open(source,{history:{dir:'.pi/deepclause/repl'},llmBackend:backend});
    expect(errors(await chat(first.repl,'first'))).toEqual([]);
    const id=first.repl.session.getSessionId(); await first.repl.dispose(); sessions.splice(sessions.indexOf(first.repl),1);
    const restored=await open('',{workspacePath:first.workspace,sessionId:id,resume:true,history:{dir:'.pi/deepclause/repl'},llmBackend:backend});
    expect(requests).toHaveLength(1); // Reading/opening does not execute hooks.
    expect(errors(await chat(restored.repl,'second'))).toEqual([]);
    expect(requests[1].messages.filter(message=>message.content==='Hook system rule')).toHaveLength(1);
    expect(requests[1].messages.some(message=>message.content==='Turn counter: 2')).toBe(true);
    expect(requests[1].messages.some(message=>message.content==='normal reply')).toBe(true);
  });

  it('refuses replay of interrupted initialization', async () => {
    const first=await open(`${initialize}\nmessage(_,S,S,reply("done")).\n${shell()}`,{history:{dir:'.pi/deepclause/repl'}});
    await chat(first.repl); const id=first.repl.session.getSessionId(); await first.repl.dispose(); sessions.splice(sessions.indexOf(first.repl),1);
    const file=path.join(first.workspace,'.pi/deepclause/repl/sessions',id,'harness.json'); const data=JSON.parse(await fs.readFile(file,'utf8'));
    data.workHooks.initialization='running'; await fs.writeFile(file,JSON.stringify(data));
    const restored=await open('',{workspacePath:first.workspace,sessionId:id,resume:true,history:{dir:'.pi/deepclause/repl'}});
    expect(errors(await chat(restored.repl)).join()).toContain('will not be replayed');
  });

  it('refuses restoration if required hook state is lost instead of rerunning initialization', async () => {
    const first=await open(`${initialize}\nmessage(_,S,S,reply("done")).\n${shell()}`,{history:{dir:'.pi/deepclause/repl'}});
    await chat(first.repl);const id=first.repl.session.getSessionId();await first.repl.dispose();sessions.splice(sessions.indexOf(first.repl),1);
    const file=path.join(first.workspace,'.pi/deepclause/repl/sessions',id,'harness.json');const data=JSON.parse(await fs.readFile(file,'utf8'));delete data.workHooks;await fs.writeFile(file,JSON.stringify(data));
    await expect(open('',{workspacePath:first.workspace,sessionId:id,resume:true,history:{dir:'.pi/deepclause/repl'}})).rejects.toThrow('will not be replayed');
  });

  it.each(['state{bad:call(halt)}','state{bad:_}','state{bad:9007199254740992}'])('rejects unsupported state %s without a fallback', async state => {
    let calls=0;
    const {repl}=await open(`message(_,_,${state},continue).\n${shell('_{on_message:"message"}')}`,{llmBackend:{complete:async()=>{calls++;return {text:'unsafe'};}}});
    expect(errors(await chat(repl)).join()).toContain('hook_state'); expect(calls).toBe(0);
  });

  it('commits rejection state but not rejected input or staged memory', async () => {
    const requests:LLMBackendRequest[]=[];
    const {repl}=await open(`${initialize}\nmessage(C,S0,state{turns:N},D) :- get_dict(turns,S0,Old),N is Old+1,get_dict(message,C,Text), (Text=="bad" -> user("discard note"),D=reject("not accepted");user("counter {N}"),D=continue).\n${shell()}`,{llmBackend:{complete:async request=>{requests.push(request);return {text:'ok'};}}});
    expect(errors(await chat(repl,'bad')).join()).toContain('not accepted');
    expect(errors(await chat(repl,'good'))).toEqual([]);
    expect(requests).toHaveLength(1);
    expect(requests[0].messages.some(message=>['bad','discard note'].includes(message.content))).toBe(false);
    expect(requests[0].messages.some(message=>message.content==='counter 2')).toBe(true);
  });

  it('cancels a blocked hook, discards its memory, and remains usable', async () => {
    let started!:()=>void; const waiting=new Promise<void>(resolve=>{started=resolve;});
    const {repl}=await open(`${initialize}\nmessage(C,S,S,reply("done")) :- get_dict(message,C,Text),(Text=="slow" -> user("must not leak"),input("Waiting",_);true).\n${shell()}`,{onInput:async()=>{started();return new Promise<string>(()=>{});}});
    const controller=new AbortController(); const running=chat(repl,'slow',controller.signal); await waiting;
    controller.abort(new Error('cancel hook')); expect(errors(await running).join()).toContain('cancel hook');
    expect((await chat(repl,'next')).find(event=>event.type==='answer')?.content).toBe('done');
    expect(()=>repl.session.steer('bypass')).toThrow('Steering');
  });

  it('shares the model budget between a nested hook task and the outer assistant', async () => {
    let calls=0;
    const {repl}=await open(`message(_,S,S,continue) :- with_tools([],prompt("A note",string(Note))),user("{Note}").\n${shell('_{on_message:"message"}')}`,{maxModelCalls:1,llmBackend:{complete:async request=>{calls++;const variable=(request.tools!.find(tool=>tool.name==='set_result')!.parameters as any).properties.variable.enum[0];return {text:'',toolCalls:[{id:'set',name:'set_result',arguments:{variable,value:'note'}},{id:'finish',name:'finish',arguments:{success:true}}]};}}});
    expect(errors(await chat(repl)).join()).toContain('budget exhausted'); expect(calls).toBe(1);
  });

  it('preserves native tool protocol across memory-bearing hook tasks and still exposes run_workflow', async () => {
    const requests:LLMBackendRequest[]=[]; let outerCalls=0;
    const backend={complete:async(request:LLMBackendRequest)=>{
      if(request.tools?.some(tool=>tool.name==='set_result')) {
        const variable=(request.tools.find(tool=>tool.name==='set_result')!.parameters as any).properties.variable.enum[0];
        return {text:'',toolCalls:[{id:'note',name:'set_result',arguments:{variable,value:'internal note'}},{id:'done',name:'finish',arguments:{success:true}}]};
      }
      requests.push(request); outerCalls++;
      expect(request.tools?.some(tool=>tool.name==='run_workflow')).toBe(true);
      return outerCalls===1 ? {text:'',toolCalls:[{id:'work',name:'run_workflow',arguments:{name:'Echo',inputs:{}}}],providerData:{signature:'native-signature'}} : {text:'workflow finished'};
    }};
    const source=`${initialize}\nmessage(_,S,S,continue) :- with_tools([],task("Internal hook task",string(Note))),user("Hook note: {Note}").\necho("workflow result").\n${shell().replace('workflows:[]','workflows:[_{name:"Echo",goal:"echo",inputs:[],outputs:[_{name:"Text",type:string}]}]')}`;
    const {repl,workspace}=await open(source,{llmBackend:backend,history:{dir:'.pi/deepclause/repl'}});
    expect(errors(await chat(repl,'first'))).toEqual([]);
    expect(errors(await chat(repl,'second'))).toEqual([]);
    expect(requests[2].messages.find(message=>message.toolCalls?.[0]?.id==='work')).toMatchObject({providerData:{signature:'native-signature'}});
    expect(requests[2].messages.find(message=>message.toolCallId==='work')?.content).toContain('workflow result');
    const id=repl.session.getSessionId();await repl.dispose();sessions.splice(sessions.indexOf(repl),1);
    const restored=await open('',{workspacePath:workspace,sessionId:id,resume:true,history:{dir:'.pi/deepclause/repl'},llmBackend:backend});
    expect(errors(await chat(restored.repl,'third'))).toEqual([]);
    expect(requests[3].messages.find(message=>message.toolCalls?.[0]?.id==='work')).toMatchObject({providerData:{signature:'native-signature'}});
  });

  it('keeps manual-workflow harness memory separate from hook context', async () => {
    const source=`${initialize}\nmessage(_,S,S,reply("done")) :- user("hook-only memory").\nremember :- user("workflow-only memory").\n${shell().replace('workflows:[]','workflows:[_{name:"Remember",goal:"remember",inputs:[],outputs:[]}]')}`;
    const {repl}=await open(source);
    for await(const _ of repl.runWorkflow('Remember')) { /* consume */ }
    const before=repl.session.harnessMemory(); expect(before.some(message=>message.content==='workflow-only memory')).toBe(true);
    expect(errors(await chat(repl))).toEqual([]);expect(repl.session.harnessMemory()).toEqual(before);
  });

  it('does not run hooks for a manual workflow', async () => {
    const {repl}=await open(`initialize(_,_,_,_) :- throw(should_only_run_on_chat).\nmessage(_,S,S,continue).\necho("result").\n${shell().replace('workflows:[]','workflows:[_{name:"Echo",goal:"echo",inputs:[],outputs:[_{name:"Text",type:string}]}]')}`);
    const events:DMLEvent[]=[];for await(const event of repl.runWorkflow('Echo')) events.push(event);
    expect(events.find(event=>event.workflow)?.workflow?.result).toMatchObject({ok:true,outputs:{Text:'result'}});
    expect(errors(await chat(repl)).join()).toContain('should_only_run_on_chat');
  });

  it('runs the shipped routing harness with scoped models and no extra outer math call', async () => {
    const source=await fs.readFile(new URL('../sdk-examples/hooked-agent.dml',import.meta.url),'utf8');
    const requests:LLMBackendRequest[]=[];
    const {repl}=await open(source,{modelResolver:{resolve:async()=>({provider:'deepseek',id:'deepseek-flash'}),catalog:()=>[],describe:()=>''},llmBackend:{complete:async request=>{
      requests.push(request);
      const result=request.tools?.find(tool=>tool.name==='set_result');
      if(!result) return {text:'Text answer'};
      const variable=(result.parameters as any).properties.variable.enum[0];
      const classification=request.messages.some(message=>message.content.includes('Classify the message'));
      const math=request.messages.some(message=>message.content.includes('2+2'));
      const value=classification ? (math?'MATH':'TEXT') : '4. Two plus two is four.';
      return {text:'',toolCalls:[{id:'set',name:'set_result',arguments:{variable,value}},{id:'done',name:'finish',arguments:{success:true}}]};
    }}});
    const first=await chat(repl,'2+2');expect(errors(first)).toEqual([]);
    expect(first.find(event=>event.type==='answer')?.content).toBe('4. Two plus two is four.'); expect(requests).toHaveLength(2);
    expect(requests[1].target).toMatchObject({provider:'deepseek',id:'deepseek-flash'});
    expect(errors(await chat(repl,'Explain a metaphor'))).toEqual([]);expect(requests).toHaveLength(4);
    expect(requests[3].target).toBeUndefined();
    expect(requests[3].messages.some(message=>message.content==='Harness routing note for this turn: text.')).toBe(true);
  });

  it('does not execute initialization if its required checkpoint cannot be persisted', async () => {
    let calls=0;
    const {repl}=await open(`initialize(_,_,state{},continue) :- llm("initialization",_).\nmessage(_,S,S,reply("done")).\n${shell()}`,{history:{dir:'.pi/deepclause/repl'},llmBackend:{complete:async()=>{calls++;return {text:'started'};}}});
    const failure=vi.spyOn(HistoryStore.prototype,'writeSessionHarness').mockRejectedValue(new Error('checkpoint disk failure'));
    try { expect(errors(await chat(repl)).join()).toContain('checkpoint disk failure');expect(calls).toBe(0); }
    finally { failure.mockRestore(); }
  });

  it('round-trips declarations and refuses unsupported or missing hooks', async () => {
    const {repl}=await open(`${initialize}\nmessage(_,S,S,continue).\n${shell()}`);
    const spec=(await repl.workSpec()).shell!;
    expect(renderWorkShell(spec)).toContain('hooks: _{on_message: "message", on_start: "initialize"}');
    expect(validateWorkShell({...spec,hooks:{on_message:'missing'}},[]).join()).toContain('missing/4');
    expect(validateWorkShell({...spec,hooks:{on_tool_call:'future'} as any}).join()).toContain('unsupported');
  });
});

describe('lossless hook memory bridge',()=>{
  it('preserves complete native tool groups and media without exposing provider blobs to DML',()=>{
    const messages:LLMBackendMessage[]=[{role:'user',content:'question'}, {role:'assistant',content:'',toolCalls:[{id:'call1',name:'lookup',arguments:{key:'value'}}],providerData:{signature:'opaque-native-data'}}, {role:'tool',content:'result',toolCallId:'call1',toolName:'lookup'}, {role:'user',content:'image',mediaRefs:[{path:'image.png',mimeType:'image/png'}]}];
    const bridge=new HookMemoryBridge(messages); const term=bridge.seedTerm(); expect(term).not.toContain('opaque-native-data');
    // Test actual DML round-tripping separately; an empty result deliberately clears all groups.
    expect(bridge.commit([])).toEqual([]);
    expect(()=>new HookMemoryBridge(messages.slice(0,2))).toThrow('incomplete');
  });
});
