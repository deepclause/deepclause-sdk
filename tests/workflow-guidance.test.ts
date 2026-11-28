import { afterEach, describe, expect, it } from 'vitest';
import { createHarnessRepl, type HarnessRepl } from '../src/repl/index.js';
import { renderWorkShell, renderWorkflowDeclaration, validateWorkShell, workInvocation, workToolParameters } from '../src/work/index.js';
import type { ShellSpec, ShellWorkflow } from '../src/types.js';
import { describeEnvironment, describeCurrentTime } from '../src/system/environment.js';
import { buildToolCatalog, createReplToolset } from '../src/repl/toolset.js';
import { capabilitySummary, WORKFLOW_AUTHOR_PROMPT } from '../src/serve/capabilities.js';
import { descendWorkflowCall } from '../src/serve/workflow-calls.js';
import { relocateAssetReferences } from '../src/serve/workflows.js';

const sessions: HarnessRepl[]=[];
afterEach(async()=>{for(const repl of sessions.splice(0))await repl.dispose();});
const entry:ShellWorkflow={name:'Defaults',description:'Demonstrates optional typed inputs',goal:'run',inputs:[
  {name:'Date',type:'string',description:'Empty means today UTC',default:''},
  {name:'Count',type:'integer',default:0,required:false},
  {name:'Enabled',type:'boolean',default:false},
],outputs:[{name:'Result',type:'string',description:'Resolved date'}]};
const shell:ShellSpec={kind:'workflow',system:'',hostTools:[],tools:[],workflows:[entry],welcome:''};

describe('workflow author contracts',()=>{
 it('relocates every bundle-relative reference to a linked asset, and leaves prose untouched',()=>{
  const assets=[{path:'scripts/fetch.py',published:'.pi/deepclause/serve/workflows/news/versions/abc/assets/scripts/fetch.py'},{path:'scripts/self.py',published:'.pi/deepclause/serve/workflows/news/versions/abc/assets/scripts/self.py'}];
  const source=[
   'script_file(fetch_py,"scripts/fetch.py").',
   'script_file(self_py,\'./scripts/self.py\').',
   'run(Out) :- exec(bash(argv:["python3","scripts/fetch.py","--max","15"]),R),get_dict(stdout,R,Out).',
   'run2(Out) :- exec(bash(command:"python3 scripts/fetch.py"),R),get_dict(stdout,R,Out).',
   'doc(run/1,"Uses scripts/fetch.py and its own linked copy").',
   'note("scripts/fetch.py").',
  ].join('\n');
  const rewritten=relocateAssetReferences(source,assets);
  expect(rewritten).toContain('script_file(fetch_py,".pi/deepclause/serve/workflows/news/versions/abc/assets/scripts/fetch.py").');
  expect(rewritten).toContain('script_file(self_py,".pi/deepclause/serve/workflows/news/versions/abc/assets/scripts/self.py").');
  expect(rewritten).toContain('argv:["python3",".pi/deepclause/serve/workflows/news/versions/abc/assets/scripts/fetch.py","--max","15"]');
  expect(rewritten).toContain('note(".pi/deepclause/serve/workflows/news/versions/abc/assets/scripts/fetch.py").');
  // Prose and command strings are not silently rewritten; authors resolve those from script_file/2.
  expect(rewritten).toContain('doc(run/1,"Uses scripts/fetch.py and its own linked copy").');
  expect(rewritten).toContain('command:"python3 scripts/fetch.py"');
  expect(relocateAssetReferences('a("scripts/other.py").',assets)).toBe('a("scripts/other.py").');
 });
 it('defaults only omitted values; preserves empty strings, zero and false; rejects null and unknown inputs',()=>{
  expect(validateWorkShell(shell)).toEqual([]);
  expect(workInvocation(entry,{})).toEqual({goal:'run("", 0, false, Out1)',inputs:{Date:'',Count:0,Enabled:false}});
  expect(workInvocation(entry,{Date:'2026-01-02',Count:4,Enabled:true}).inputs).toEqual({Date:'2026-01-02',Count:4,Enabled:true});
  expect(workInvocation(entry,{Date:''}).inputs.Date).toBe('');
  expect(()=>workInvocation(entry,{Date:null})).toThrow('missing');
  expect(()=>workInvocation(entry,{Other:1})).toThrow('unknown input');
  const schema=workToolParameters(entry);
  expect(schema.required).toEqual([]);
  expect(schema.properties?.Date).toMatchObject({description:'Empty means today UTC',default:''});
  for(const invalid of [{name:'X',type:'string',required:false},{name:'X',type:'integer',default:'3'},{name:'X',type:'string',default:'',required:true}]){
   expect(validateWorkShell({...shell,workflows:[{...entry,inputs:[invalid]}]}).length).toBeGreaterThan(0);
  }
  expect(validateWorkShell({...shell,workflows:[{...entry,outputs:[{name:'Result',type:'string',default:''}]}]}).join(' ')).toContain('output Result');
 });
 it('round-trips field metadata through declarations, shells, Prolog normalization and execution without a model',async()=>{
  for(const source of [renderWorkflowDeclaration(entry),renderWorkShell(shell)]){
   let calls=0;const repl=await createHarnessRepl({model:'fixture',provider:'openai',mode:'work',workflowOnly:source.startsWith('workflow('),tools:new Map(),history:false,llmBackend:{complete:async()=>{calls++;return {text:'unused'};}}});sessions.push(repl);
   expect((await repl.session.loadCode(`${source}\nrun(Date,_,_,Date).`)).error).toBeUndefined();
   const spec=await repl.workSpec();expect(spec.diagnostics).toEqual([]);expect(spec.shell?.workflows[0]).toMatchObject(entry);
   const results=[];for await(const event of repl.runWorkflow('Defaults',{}))if(event.workflow)results.push(event.workflow.result);
   expect(results).toMatchObject([{ok:true,outputs:{Result:''}}]);expect(calls).toBe(0);
  }
 });
 it('shows complete planning text from non-streaming backends without duplicating real streams',async()=>{
  for(const streaming of [false,true]){
   const repl=await createHarnessRepl({model:'fixture',provider:'openai',tools:new Map(),history:false,llmBackend:{complete:async request=>{if(streaming)request.onText?.('A proposed plan.');return {text:'A proposed plan.'};}}});sessions.push(repl);
   const text:string[]=[];for await(const event of repl.prompt('Plan with me'))if(event.type==='stream' || event.type==='output')text.push(event.content ?? '');
   expect(text.join('')).toBe('A proposed plan.');
  }
 });
 it('resolves IANA and host-local clock zones without tzdata or host permissions',async()=>{
  const tools=await createReplToolset({workspacePath:process.cwd(),toolNames:null});
  const repl=await createHarnessRepl({model:'fixture',provider:'openai',tools:tools.tools,history:false});sessions.push(repl);
  try {
    const result=await repl.session.execute(`zone_date_time(0,'Asia/Shanghai',DT),zone_date_time(0,'America/New_York',NY),local_date_time(0,Local),zone_offset('Europe/Berlin',0,CET)`,1);
    expect(result.error).toBeUndefined();
    const values=Object.fromEntries(result.solutions[0].map(item=>[item.name,item.value]));
    expect(values.DT).toBe("date(1970,1,1,8,0,0.0,-28800,-,-)");
    expect(values.NY).toBe("date(1969,12,31,19,0,0.0,18000,-,-)");
    expect(values.Local).toMatch(/^date\(1969,12,31,|^date\(1970,1,1,/);
    expect(values.CET).toBe('3600');
    const bad=await repl.session.execute(`zone_date_time(0,'Not/AZone',DT)`,1);
    expect(bad.error).toContain('domain_error(timezone,Not/AZone)');expect(bad.error).toContain('Unknown time zone');
    const typing=await repl.session.execute(`zone_date_time(0,Area,DT)`,1);
    expect(typing.error).toContain('type_error(atom');
  } finally { await repl.dispose(); await tools.dispose(); }
 });
 it('provides a working Bash-free UTC clock recipe and no absent-shell suggestion',async()=>{
  const repl=await createHarnessRepl({model:'fixture',provider:'openai',tools:new Map(),history:false});sessions.push(repl);
  const stamp=Date.UTC(2026,0,2,23,59,59)/1000;
  const result=await repl.session.execute(`stamp_date_time(${stamp}, DT, 'UTC'), format_time(string(Date), "%Y-%m-%d", DT)`,1);
  expect(result.error).toBeUndefined();expect(result.solutions[0]).toContainEqual({name:'Date',value:'"2026-01-02"'});
  expect((await repl.session.execute('get_time(T)',1)).solutions).toHaveLength(1);
  expect(buildToolCatalog(new Map())).not.toContain('exec(bash');
  const report=describeEnvironment({capabilityTools:[]});expect(report).toContain('host capabilities: none');expect(report).not.toContain('exec(bash');
  expect(describeCurrentTime()).toContain('get_time(Stamp)');expect(describeCurrentTime()).not.toContain('exec(');
 });
 it('distinguishes actual registry, network backend and conversational planning guidance',()=>{
  const base={kind:'clean-room' as const,sandboxed:false,backendLabel:'host',description:'host user'};
  expect(capabilitySummary('Draft',[],base,false)).toContain('Bash/script execution: unavailable');
  expect(capabilitySummary('Run',['bash'],base,false)).toContain('does not block unsandboxed host egress');
  expect(capabilitySummary('Draft',['bash'],{...base,kind:'agentvm',sandboxed:true},false)).toContain('disabled in AgentVM');
  expect(WORKFLOW_AUTHOR_PROMPT).toContain('agree a plan in normal conversation');expect(WORKFLOW_AUTHOR_PROMPT).toContain('Do not replace fresh evidence');
 });
 it('bounds workflow ancestry and shares one call budget across siblings without changing a parent path',()=>{
  const root={budget:{calls:0},ancestors:['root']};
  const a=descendWorkflowCall(root,'a'),b=descendWorkflowCall(root,'b');
  expect(root.ancestors).toEqual(['root']);expect(a.ancestors).toEqual(['root','a']);expect(b.ancestors).toEqual(['root','b']);
  expect(a.budget).toBe(b.budget);expect(()=>descendWorkflowCall(a,'root')).toThrow('Recursive');
  const c=descendWorkflowCall(a,'c'),d=descendWorkflowCall(c,'d');
  expect(()=>descendWorkflowCall(d,'e')).toThrow('depth limit');
  while(root.budget.calls<16)descendWorkflowCall(root,'sibling');
  expect(()=>descendWorkflowCall(root,'one-too-many')).toThrow('budget exhausted');
 });
 it('discovers host workflows read-only and requires an explicit runtime grant for DML composition',async()=>{
  const repl=await createHarnessRepl({model:'fixture',provider:'openai',tools:new Map(),history:false});sessions.push(repl);
  repl.session.setHostWorkflowCatalog({entries:[entry],run:async()=>{throw new Error('must not run');}});
  const index=await repl.session.reference('workflows');expect(index).toContain('Defaults');
  const page=await repl.session.reference('workflows',{section:'defaults'});expect(page).toContain('Empty means today UTC');
  const denied=await repl.session.execute('run_workflow("Defaults", _{}, R)',1);
  expect(denied.error).toContain('Tool not found: run_workflow');
 });
});
