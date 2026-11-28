import {afterEach, describe, expect, it} from 'vitest';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';
import {execFile} from 'node:child_process';
import {promisify} from 'node:util';
import {startServe, type ServeOptions} from '../src/serve/server.js';
import type {LLMBackend} from '../src/types.js';

const execute=promisify(execFile),json=JSON.stringify;
const example=new URL('../sdk-examples/deep-research.dml',import.meta.url);
const helper=new URL('../sdk-examples/deep-research.py',import.meta.url);
const quote='Evidence from controlled studies remains limited for this research question.';
const providers=['duckduckgo','bing','crossref','europepmc','github','hackernews'];
const plan={workstreams:Array.from({length:3},(_,i)=>({question:`Investigate aspect ${i+1}`,searches:providers.slice(i*2,i*2+2).map(provider=>({provider,query:`battery reliability ${provider}`}))}))};
const oversizedPlan={workstreams:[
 {question:'Resource adequacy and capacity accreditation',searches:[{provider:'bing',query:'ISO-NE PJM ELCC reform'},{provider:'crossref',query:'energy storage capacity credit'},{provider:'bing',query:'AEMO NEM capacity credit'}]},
 {question:'Operating reliability and field data',searches:[{provider:'bing',query:'ERCOT frequency response'},{provider:'bing',query:'grid forming black start'},{provider:'crossref',query:'inverter fault field measurement'}]},
 {question:'Limits and counterarguments',searches:[{provider:'bing',query:'Moss Landing fire'},{provider:'bing',query:'multi-day duration limits'},{provider:'github',query:'ELCC reliability model'},{provider:'crossref',query:'degradation and availability'}]}
]};
const payloads={
 'html.duckduckgo.com':`<a class="result__a" href="https://example.org/ddg">Study</a><a class="result__snippet">${quote}</a>`,
 'www.bing.com':`<rss><channel><item><title>Study</title><link>https://example.org/bing</link><description>${quote}</description></item></channel></rss>`,
 'api.crossref.org':json({message:{items:[{title:['Study'],URL:'https://doi.org/10.0000/example',abstract:quote}]}}),
 'www.ebi.ac.uk':json({resultList:{result:[{title:'Study',source:'MED',id:'123',abstractText:quote}]}}),
 'api.github.com':json({items:[{full_name:'demo/repo',html_url:'https://github.com/demo/repo',description:quote}]}),
 'hn.algolia.com':json({hits:[{title:'Study discussion',objectID:'123',story_text:quote}]})
};
// Replace only the HTTP boundary in a temporary copy, not the shipped adapter.
// Production has no offline/test mode, fixture packets, or arbitrary URL endpoint.
const injection=`\n_TEST_RESPONSES = ${json(json(payloads))}\ndef http_get(url):\n    if 'network-failure' in url: raise OSError('network unavailable')\n    allowed_url(url)\n    return json.loads(_TEST_RESPONSES)[urllib.parse.urlsplit(url).netloc]\n\n`;
const roots:string[]=[],servers:Awaited<ReturnType<typeof startServe>>[]=[];
afterEach(async()=>{for(const server of servers.splice(0))await server.close();for(const root of roots.splice(0))await fs.rm(root,{recursive:true,force:true});});
async function workspace(){const root=await fs.mkdtemp(path.join(os.tmpdir(),'dc-research-'));roots.push(root);await fs.mkdir(path.join(root,'sdk-examples'));const source=await fs.readFile(helper,'utf8');await fs.writeFile(path.join(root,'sdk-examples/deep-research.py'),source.replace('if __name__ == "__main__":',injection+'if __name__ == "__main__":'));return root;}
async function io(root:string,...args:string[]){const {stdout}=await execute('python3',['sdk-examples/deep-research.py',...args],{cwd:root,maxBuffer:1024*1024});return JSON.parse(stdout);}
async function initialized(){const root=await workspace(),{run}=await io(root,'init','Assess battery reliability: scope, counterevidence and research limits.');const prepared=await io(root,'prepare',run,json(plan));return{root,run,prepared};}
async function evidence(root:string,run:string){const fetched=JSON.parse((await io(root,'search',run,'investigator-1')).context);const source=fetched.sources[0];await io(root,'worker',run,'investigator-1',json({findings:[{claim:'Evidence is limited.',source_id:source.id,quote}],gaps:['More independent evidence is needed.']}));await io(root,'collect',run,json([{accepted:1}]));return source;}

describe('planned search adapters and evidence helper',()=>{
 it('executes all six providers through their real parsers, saving the chosen queries and provenance',async()=>{
  const {root,run}=await initialized();expect(Object.keys((await io(root,'providers')).providers)).toEqual(providers);
  for(let i=1;i<=3;i++){
   const result=JSON.parse((await io(root,'search',run,`investigator-${i}`)).context);
   expect(result.searches.map((s:any)=>s.status)).toEqual(['ok','ok']);expect(result.sources).toHaveLength(2);
   expect(result.sources.every((s:any)=>s.text.includes(quote))).toBe(true);
   expect(result.sources.map((s:any)=>s.provenance)).toEqual(providers.slice((i-1)*2,i*2));
  }
 });
 it('checks quotes and citations against actual search text, not model-invented sources',async()=>{
  const {root,run}=await initialized();const source=await evidence(root,run);
  await io(root,'worker',run,'investigator-1',json({findings:[{claim:'supported',source_id:source.id,quote},{claim:'invented passage',source_id:source.id,quote:'This passage never appeared in a result.'},{claim:'invented source',source_id:'UNKNOWN',quote}],gaps:[]}));
  const review=JSON.parse((await io(root,'collect',run,'[]')).review);expect(review.evidence).toHaveLength(1);expect(review.rejected_findings).toHaveLength(2);
  await io(root,'draft',run,json({claims:[{statement:'Evidence is limited.',evidence_ids:['E1']},{statement:'A universal benefit is proven.',evidence_ids:['E1']},{statement:'Invented reference',evidence_ids:['E999']}],uncertainties:['Transferability remains uncertain.']}));
  await expect(io(root,'finish',run,json({supported_claims:['P999'],issues:[]}))).rejects.toThrow();
  expect((await io(root,'finish',run,json({supported_claims:['P1'],issues:['P2 overclaims.']}))).message).toContain('partial');
  const report=(await io(root,'report',run)).text;expect(report).toContain('Evidence is limited.');expect(report.split('## Gaps')[0]).not.toContain('A universal benefit is proven');expect(report).toContain(quote);expect(report).toContain('NOT fetched');expect(report).toContain('Executed searches');
  await expect(io(root,'cancel',run)).rejects.toThrow('already terminal');
 });
 it('validates provider IDs, global search bounds, duplicates, paths and follow-up budgets',async()=>{
  const {root,run}=await initialized();
  for(const bad of [{workstreams:[]},{workstreams:plan.workstreams.map(s=>({...s,searches:[{provider:'https://evil.example',query:'q'}]}))},{workstreams:plan.workstreams.map(s=>({...s,searches:[{provider:'bing',query:'duplicate'}]}))}])await expect(io(root,'prepare',run,json(bad))).rejects.toThrow();
  await expect(io(root,'search',run,'../escape')).rejects.toThrow();await expect(io(root,'status','../other')).rejects.toThrow();
  await expect(io(root,'critique',run,json({issues:[],follow_up:'more',searches:[{provider:'bing',query:'a'},{provider:'bing',query:'b'},{provider:'bing',query:'c'}]}))).rejects.toThrow();
 });
 it('accepts the reported 3/3/4 search shape, preserves its proposal and executes at most nine searches',async()=>{
  const {root,run}=await initialized();
  const prepared=await io(root,'prepare',run,json(oversizedPlan));expect(prepared.assignments).toHaveLength(3);
  expect(prepared.adjustments).toHaveLength(1);expect(prepared.adjustments[0].omitted).toEqual([{provider:'bing',query:'multi-day duration limits'}]);
  const directory=path.join(root,'.pi/deepclause/research',run);
  const accepted=JSON.parse(await fs.readFile(path.join(directory,'plan.json'),'utf8'));
  expect(accepted.workstreams.map((s:any)=>s.searches.length)).toEqual([3,3,3]);
  expect(JSON.parse(await fs.readFile(path.join(directory,'plan-proposal.json'),'utf8')).workstreams[2].searches).toHaveLength(4);
  let executed=0;for(let i=1;i<=3;i++)executed+=JSON.parse((await io(root,'search',run,`investigator-${i}`)).context).searches.length;
  expect(executed).toBe(9);
  await evidence(root,run);const review=JSON.parse((await io(root,'collect',run,'[]')).review);
  expect(review.warnings.some((warning:string)=>warning.includes('multi-day duration limits'))).toBe(true);
  const invalid=structuredClone(oversizedPlan);invalid.workstreams[2].searches.push({provider:'not-a-provider',query:'must not be ignored'});
  await expect(io(root,'prepare',run,json(invalid))).rejects.toThrow('Unknown search provider');
 });
 it('records network failures and never replays an interrupted batch',async()=>{
  const {root,run}=await initialized();const failing={workstreams:plan.workstreams.map((s,i)=>({...s,searches:[{provider:'bing',query:`network-failure ${i}`}]}))};await io(root,'prepare',run,json(failing));
  await expect(io(root,'search',run,'investigator-1')).rejects.toThrow('No usable search results');
  const directory=path.join(root,'.pi/deepclause/research',run);const batch=JSON.parse(await fs.readFile(path.join(directory,'search-investigator-1.json'),'utf8'));expect(batch.searches[0].status).toBe('error');
  await fs.writeFile(path.join(directory,'search-investigator-2.json'),json({state:'running',sources:[],searches:[]}));await expect(io(root,'search',run,'investigator-2')).rejects.toThrow('no automatic retry');
  await io(root,'cancel',run);await expect(io(root,'search',run,'investigator-3')).rejects.toThrow('cancelled');expect((await io(root,'status',run)).state).toBe('cancelled');
 });
 it('rejects out-of-catalog endpoints and redirects, and reports anti-bot challenges without bypass',async()=>{
  const root=await workspace();const program=`import importlib.util\ns=importlib.util.spec_from_file_location('r','sdk-examples/deep-research.py');m=importlib.util.module_from_spec(s);s.loader.exec_module(m)\nfor url in ['http://127.0.0.1/private','https://api.github.com.evil.example/','https://api.github.com:443/']:\n try: m.allowed_url(url)\n except ValueError: pass\n else: raise AssertionError('unsafe endpoint')\nm.http_get=lambda url:'<form id="challenge-form">challenge</form>'\ntry: m.search_provider('duckduckgo','topic')\nexcept ValueError as e: assert 'challenged' in str(e)\nelse: raise AssertionError('invented search results')`;
  await execute('python3',['-c',program],{cwd:root});
 });
});
async function until<T>(read:()=>Promise<T>,predicate:(value:T)=>boolean,timeout=60000){const end=Date.now()+timeout;while(Date.now()<end){const value=await read();if(predicate(value))return value;await new Promise(r=>setTimeout(r,50));}throw Error('Timed out waiting for research');}
function model(options:{followUp?:boolean;block?:boolean;failFirst?:boolean;rejectFirst?:boolean;oversized?:boolean}={}){
 const calls:string[]=[];let launches=0,control:{tool:string;run:string}|undefined;
 const backend:LLMBackend={complete:async request=>{
  if(request.messages[0]?.content.includes('Generate a short session title'))return{text:'Battery research'};
  const setter=request.tools?.find(tool=>tool.name==='set_result');
  if(!setter){if(control){const next=control;control=undefined;return{text:'',toolCalls:[{id:'control',name:next.tool,arguments:{run:next.run}}]};}if(request.messages.some(m=>m.toolName==='StartResearch'))return{text:'Research started.'};launches++;return{text:'',toolCalls:[{id:'launch',name:'StartResearch',arguments:{question:'Assess battery reliability and research limitations.'}}]};}
  const content=request.messages.map(m=>m.content).join('\n');let value:unknown;
  if(content.includes('RESEARCH_PLAN:')){calls.push('plan');value=options.oversized?oversizedPlan:plan;}
  else if(content.includes('RESEARCH_INVESTIGATOR:')){
   calls.push('investigator');if(options.failFirst&&calls.filter(c=>c==='investigator').length===1)throw Error('Investigator unavailable');
   if(options.block)return new Promise((_,reject)=>{if(request.signal?.aborted)reject(Error('cancelled'));else request.signal?.addEventListener('abort',()=>reject(Error('cancelled')),{once:true});});
   const id=content.match(/S[0-9a-f]{12}/)?.[0];if(!id)throw Error('Missing real search source IDs');
   value={findings:[{claim:'Evidence is limited.',source_id:id,quote:options.rejectFirst&&calls.filter(c=>c==='investigator').length===1?'An invented passage never present in the search.':quote}],gaps:['More independent evidence is needed.']};
  }else if(content.includes('RESEARCH_SKEPTIC:')){calls.push('skeptic');value={issues:['Snippets are not full-document verification.'],follow_up:options.followUp?'Check counterevidence':'',searches:options.followUp?[{provider:'crossref',query:'battery reliability counterevidence'}]:[]};}
  else if(content.includes('RESEARCH_SYNTHESIS:')){calls.push('synthesis');value={claims:[{statement:'The returned search evidence is limited.',evidence_ids:['E1']}],uncertainties:['Original papers require review.']};}
  else if(content.includes('RESEARCH_AUDIT:')){calls.push('audit');value={supported_claims:['P1'],issues:[]};}
  else throw Error('Unexpected model phase');
  const variable=(setter.parameters as any).properties.variable.enum[0];return{text:'',toolCalls:[{id:'set',name:'set_result',arguments:{variable,value}},{id:'finish',name:'finish',arguments:{success:true}}]};
 }};return{backend,calls,control(tool:string,run:string){control={tool,run};},get launches(){return launches;}};
}
async function startResearch(options:Parameters<typeof model>[0]={},extra:Partial<ServeOptions>={}){
 const root=await workspace();await fs.copyFile(example,path.join(root,'research.dml'));const scripted=model(options);
 const server=await startServe({workspace:root,file:'research.dml',port:0,model:'test',provider:'openai',backend:scripted.backend,tools:['bash'],...extra});servers.push(server);
 const api=async(route:string,body?:unknown)=>{const response=await fetch(`${server.url}/api/${route}`,{method:body===undefined?'GET':'POST',headers:{Authorization:`Bearer ${server.token}`,...(body===undefined?{}:{'content-type':'application/json'})},body:body===undefined?undefined:json(body)});return{status:response.status,value:await response.json() as any};};
 const id=(await api('sessions')).value.sessions.find((s:any)=>s.state==='ready').id;expect((await api(`sessions/${id}/operations`,{kind:'chat',text:'Research battery reliability'})).status).toBe(202);return{root,api,id,scripted};
}
describe('search-led Work harness: actual bash/Python/L2 orchestration with HTTP fixtures',()=>{
 it.each([false,true])('plans and executes six searches, optional follow-up=%s, and posts one report without a browser',async followUp=>{
  const {root,api,id,scripted}=await startResearch({followUp});await until(()=>api(`sessions/${id}`),r=>r.value.backgroundMessages===1&&!r.value.operation);
  const [run]=await fs.readdir(path.join(root,'.pi/deepclause/research'));const directory=path.join(root,'.pi/deepclause/research',run);expect((await io(root,'status',run)).state).toBe('completed');expect(scripted.launches).toBe(1);expect(scripted.calls.filter(c=>c==='investigator')).toHaveLength(followUp?4:3);
  let searches=0;for(const file of (await fs.readdir(directory)).filter(f=>f.startsWith('search-')))searches+=JSON.parse(await fs.readFile(path.join(directory,file),'utf8')).searches.length;expect(searches).toBe(followUp?7:6);
  expect((await io(root,'report',run)).text).toContain('NOT fetched');
  const events=(await api(`events/history?sessionId=${id}`)).value.events;expect(events.some((e:any)=>e.payload?.toolName==='bash')).toBe(true);expect(events.some((e:any)=>e.payload?.toolName==='python')).toBe(false);expect(events.filter((e:any)=>e.kind==='runtime'&&e.payload.type==='agent_message')).toHaveLength(1);
 },120000);
 it('finishes a model-produced over-budget plan with disclosed omissions rather than aborting',async()=>{
  const {root,api,id}=await startResearch({oversized:true});await until(()=>api(`sessions/${id}`),r=>r.value.backgroundMessages===1&&!r.value.operation);
  const [run]=await fs.readdir(path.join(root,'.pi/deepclause/research'));
  expect((await io(root,'status',run)).state).toBe('partial');
  expect((await io(root,'report',run)).text).toContain('Search budget adjustment');
 },120000);
 it('retains a partial report after rejecting unsupported investigator findings',async()=>{
  const {root,api,id}=await startResearch({rejectFirst:true});await until(()=>api(`sessions/${id}`),r=>r.value.backgroundMessages===1&&!r.value.operation);const [run]=await fs.readdir(path.join(root,'.pi/deepclause/research'));expect((await io(root,'status',run)).state).toBe('partial');
 },120000);
 it('reports a hard investigator crash without retrying searches or claiming a completed report',async()=>{
  const {root,api,id,scripted}=await startResearch({failFirst:true});await until(()=>api(`sessions/${id}`),r=>r.value.backgroundMessages===1&&!r.value.operation);const [run]=await fs.readdir(path.join(root,'.pi/deepclause/research'));expect((await io(root,'status',run)).state).toBe('failed');expect(scripted.launches).toBe(1);expect(scripted.calls).not.toContain('audit');
 },120000);
 it('cancels the live supervisor and linked investigators through the Work tool',async()=>{
  const {root,api,id,scripted}=await startResearch({block:true});await until(async()=>scripted.calls.filter(c=>c==='investigator').length,n=>n===3);await until(()=>api(`sessions/${id}`),r=>!r.value.operation);const [run]=await fs.readdir(path.join(root,'.pi/deepclause/research'));scripted.control('CancelResearch',run);await api(`sessions/${id}/operations`,{kind:'chat',text:'Cancel this research run'});await until(()=>api(`sessions/${id}`),r=>!r.value.operation&&r.value.processes.every((p:any)=>['done','killed','crashed','interrupted'].includes(p.state)));expect((await io(root,'status',run)).state).toBe('cancelled');expect(scripted.calls).not.toContain('synthesis');
 },120000);
 it('refuses missing bash without claiming research results',async()=>{
  const {root,api,id,scripted}=await startResearch({}, {tools:[]});await until(()=>api(`sessions/${id}`),r=>!r.value.operation);expect(scripted.calls).toEqual([]);await expect(fs.readdir(path.join(root,'.pi/deepclause/research'))).rejects.toThrow();
 },60000);
});
