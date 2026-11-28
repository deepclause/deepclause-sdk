import {expect,it} from 'vitest';
import {broadcastToRecipients} from '../src/serve/agent-broadcast.js';
const agents=Array.from({length:5},(_,i)=>({id:'s_'+i,name:'Agent '+i,status:'idle'}));
const accepted=(id:string)=>({status:'accepted',agent:id,message:'message_'+id});
const gate=()=>{let release!:()=>void;const promise=new Promise<void>(resolve=>release=resolve);return {promise,release};};

it('continues past revocation and backpressure, limits concurrency and preserves snapshot order',async()=>{
 let active=0,max=0;const attempts:string[]=[];
 const report=await broadcastToRecipients(agents,async agent=>{
  attempts.push(agent.id);max=Math.max(max,++active);await new Promise(resolve=>setTimeout(resolve,agent.id==='s_0'?12:2));active--;
  if(agent.id==='s_0')throw new Error('agent_inbox_full');if(agent.id==='s_2')throw new Error('Agent no longer allows incoming messages');return accepted(agent.id);
 },()=>true);
 expect(max).toBe(2);expect(attempts.sort()).toEqual(agents.map(agent=>agent.id));expect(report).toMatchObject({accepted:3,failed:2,skipped:0});expect(report.results.map(item=>item.agent)).toEqual(agents.map(agent=>agent.id));expect(report.results[2].reason).toContain('no longer');
});
it('skips unsent work after cancellation, while keeping already accepted acknowledgements truthful',async()=>{
 const first=gate(),both=gate(),controller=new AbortController();let entered=0;const attempts:string[]=[];
 const pending=broadcastToRecipients(agents,async agent=>{attempts.push(agent.id);if(++entered===2)both.release();await first.promise;if(agent.id==='s_1')throw new Error('cancelled before acceptance');return accepted(agent.id);},()=>true,controller.signal);
 await both.promise;controller.abort();first.release();const report=await pending;
 expect(attempts).toEqual(['s_0','s_1']);expect(report).toMatchObject({accepted:1,failed:0,skipped:4});expect(report.results[0].message).toBe('message_s_0');
});
it('stops when the originating operation changes and never retries budget failures',async()=>{
 let current=true,calls=0;
 const changed=await broadcastToRecipients(agents,async agent=>{calls++;current=false;return accepted(agent.id);},()=>current);
 expect(calls).toBe(1);expect(changed).toMatchObject({accepted:1,failed:0,skipped:4});
 const recipients=Array.from({length:20},(_,i)=>({...agents[0],id:String(i)}));calls=0;
 const budget=await broadcastToRecipients(recipients,async agent=>{if(++calls>16)throw new Error('Message delivery limit reached');return accepted(agent.id);},()=>true);
 expect(calls).toBe(20);expect(budget).toMatchObject({accepted:16,failed:4,skipped:0});
});
it('returns zero counts for an empty eligible audience',async()=>{
 expect(await broadcastToRecipients([],async()=>{throw new Error('must not send');},()=>true)).toEqual({status:'completed',accepted:0,failed:0,skipped:0,results:[]});
});
