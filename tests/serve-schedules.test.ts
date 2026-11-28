import {afterEach,describe,expect,it,vi} from 'vitest';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';
import {WorkflowScheduler} from '../src/serve/schedules.js';
const roots:string[]=[];const schedulers:WorkflowScheduler[]=[];
afterEach(async()=>{for(const scheduler of schedulers.splice(0))await scheduler.close();vi.useRealTimers();for(const root of roots.splice(0))await fs.rm(root,{recursive:true,force:true});});
async function setup(launch:ConstructorParameters<typeof WorkflowScheduler>[1]){const root=await fs.mkdtemp(path.join(os.tmpdir(),'dc-schedule-'));roots.push(root);const file=path.join(root,'schedules.json');const updates:unknown[]=[];const scheduler=new WorkflowScheduler(file,launch,item=>updates.push(structuredClone(item)));schedulers.push(scheduler);await scheduler.open();return {file,scheduler,updates};}
const definition={name:'Daily report',workflowId:'report',revision:'a'.repeat(32),inputs:{Topic:'Invoices'},when:{cron:'0 9 * * *',timezone:'Europe/Berlin'},maxRuns:3};
async function spin(check:()=>boolean){for(let i=0;i<1000;i++){if(check())return;await new Promise(resolve=>setImmediate(resolve));}throw new Error('State did not settle');}
describe('host workflow schedules',()=>{
 it('validates clocks, uses explicit timezones, restores paused and never replays effects',async()=>{
  const launch=vi.fn(async()=>({id:'run',done:Promise.resolve('succeeded')}));const {file,scheduler}=await setup(launch);
  const saved=await scheduler.create(definition);expect(saved.enabled).toBe(false);
  const active=await scheduler.control(saved.id,true);expect(active.next).toBeTruthy();expect(active.revision).toBe(definition.revision);
  expect(new Intl.DateTimeFormat('en',{hour:'numeric',hour12:false,timeZone:'Europe/Berlin'}).format(new Date(active.next!))).toBe('09');
  await scheduler.close();const restored=new WorkflowScheduler(file,launch,()=>{});schedulers.push(restored);await restored.open();expect(restored.list()[0]).toMatchObject({id:saved.id,enabled:false,runs:0});expect(launch).not.toHaveBeenCalled();
  await expect(restored.create({...definition,when:{everySeconds:1}})).rejects.toThrow('60');
  await expect(restored.create({...definition,when:{cron:'* * * * * *',timezone:'UTC'}})).rejects.toThrow('five-field');
  await expect(restored.create({...definition,when:{cron:'* * * * *',timezone:'Not/AZone'}})).rejects.toThrow();
 });
 it('checkpoints before launch, guards the entire run lifetime, skips overlap and pins revisions',async()=>{
  vi.useFakeTimers({toFake:['Date','setTimeout','clearTimeout']});vi.setSystemTime(new Date('2027-01-01T00:00:00Z'));
  let finish!:(value:string)=>void;const completed=new Promise<string>(resolve=>finish=resolve);const launched:any[]=[];
  const {file,scheduler}=await setup(async(record,occurrence)=>{const checkpoint=JSON.parse(await fs.readFile(file,'utf8'));expect(checkpoint.schedules[0].running).toContain('claim:');launched.push({record,occurrence});return {id:'actual_run',done:completed};});
  const value=await scheduler.create({...definition,when:{everySeconds:60}});await scheduler.control(value.id,true);
  await vi.advanceTimersByTimeAsync(60000);await spin(()=>launched.length===1 && scheduler.list()[0].running==='actual_run');
  await vi.advanceTimersByTimeAsync(60000);await spin(()=>scheduler.list()[0].last?.status==='skipped_busy');expect(launched).toHaveLength(1);expect(launched[0].record.revision).toBe(definition.revision);
  await expect(scheduler.revise(value.id,{name:definition.name,revision:'b'.repeat(32),inputs:{}})).rejects.toThrow('Pause');
  finish('succeeded');await spin(()=>!scheduler.list()[0].running);
  await scheduler.control(value.id,false);await scheduler.revise(value.id,{name:definition.name,revision:'b'.repeat(32),inputs:{Topic:'New'}});expect(scheduler.list()[0]).toMatchObject({enabled:false,runs:1,revision:'b'.repeat(32)});
 });
 it('rechecks workflow availability inside serialized create, resume and revision updates',async()=>{
  const launch=vi.fn(async()=>({id:'unused',done:Promise.resolve('succeeded')}));const {file,scheduler:old}=await setup(launch);await old.close();let available=true;
  const scheduler=new WorkflowScheduler(file,launch,()=>{},()=>available);schedulers.push(scheduler);await scheduler.open();const saved=await scheduler.create(definition);available=false;
  await expect(scheduler.control(saved.id,true)).rejects.toThrow('deleted');await expect(scheduler.revise(saved.id,{name:saved.name,revision:saved.revision,inputs:saved.inputs})).rejects.toThrow('deleted');await expect(scheduler.create(definition)).rejects.toThrow('deleted');
  expect((await scheduler.control(saved.id,false)).enabled).toBe(false);await scheduler.remove(saved.id);expect(scheduler.list()).toEqual([]);expect(launch).not.toHaveBeenCalled();
 });
 it('launches a one-off once and pauses on failure instead of retrying',async()=>{
  vi.useFakeTimers({toFake:['Date','setTimeout','clearTimeout']});vi.setSystemTime(new Date('2027-01-01T00:00:00Z'));
  let calls=0;const {scheduler}=await setup(async()=>{calls++;throw new Error('No capacity');});
  const value=await scheduler.create({...definition,when:{at:'2027-01-01T00:01:00Z'}});await scheduler.control(value.id,true);
  await vi.advanceTimersByTimeAsync(60000);await spin(()=>scheduler.list()[0].last?.status==='failed');expect(calls).toBe(1);expect(scheduler.list()[0]).toMatchObject({enabled:false,runs:1});
  await vi.advanceTimersByTimeAsync(3600000);expect(calls).toBe(1);await expect(scheduler.control(value.id,true)).rejects.toThrow('No future occurrence');
 });
});
