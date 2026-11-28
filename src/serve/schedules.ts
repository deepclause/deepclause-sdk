import * as fs from 'node:fs/promises';
import { randomUUID } from 'node:crypto';
import { Cron } from 'croner';
import { atomicJson } from './storage.js';

export interface Schedule {
  id: string; workflowId?: string; name: string; revision?: string; inputs: Record<string, unknown>;
  recipient?: string; when: { cron: string; timezone: string } | { everySeconds: number } | { at: string };
  enabled: boolean; maxRuns: number; runs: number; next?: string; running?: string;
  last?: { at: string; status: string; runId?: string; error?: string };
}
export class WorkflowScheduler {
  private records = new Map<string, Schedule>();
  private timers = new Map<string, ReturnType<typeof setTimeout>>();
  private tail: Promise<unknown> = Promise.resolve();
  private stopped = false;
  private active = new Set<Promise<void>>();
  constructor(private readonly file: string, private readonly launch: (schedule: Schedule, occurrence: string) => Promise<{ id: string; done: Promise<string> }>, private readonly changed: (schedule: Schedule) => void,private readonly available:(schedule:Schedule)=>boolean=()=>true) {}
  list() { return [...this.records.values()].map(item => structuredClone(item)); }
  async open() {
    let saved: { v: number; schedules: Schedule[] };
    try { saved = JSON.parse(await fs.readFile(this.file, 'utf8')); }
    catch (error) { if ((error as NodeJS.ErrnoException).code === 'ENOENT') return; throw error; }
    if (saved.v !== 1 || !Array.isArray(saved.schedules) || saved.schedules.length > 128) throw new Error('Invalid schedule store');
    for (const item of saved.schedules) {
      this.validate(item);
      item.enabled = false; delete item.next;
      if (item.running) { item.last = { at: new Date().toISOString(), status: 'interrupted', runId: item.running, error: 'Host stopped; not replayed' }; delete item.running; }
      this.records.set(item.id, item);
    }
    await this.save(); // Definitions restore paused, never execution.
  }
  validate(value: Schedule) {
    if (!value || typeof value.name !== 'string' || !value.name.trim() || value.name.length > 120 || !value.inputs || typeof value.inputs !== 'object' || Array.isArray(value.inputs) || Buffer.byteLength(JSON.stringify(value.inputs)) > 128 * 1024) throw new Error('Invalid schedule name/inputs');
    if (!Number.isSafeInteger(value.maxRuns) || value.maxRuns < 1 || value.maxRuns > 10000 || !Number.isSafeInteger(value.runs) || value.runs < 0) throw new Error('maxRuns must be 1..10000');
    const when = value.when;
    if (!when || typeof when !== 'object') throw new Error('Invalid schedule time');
    if ('cron' in when) {
      if (typeof when.cron !== 'string' || when.cron.length > 256 || when.cron.trim().split(/\s+/).length !== 5 || typeof when.timezone !== 'string') throw new Error('Use a five-field cron expression and explicit timezone');
      new Intl.DateTimeFormat('en', { timeZone: when.timezone });
      new Cron(when.cron, { timezone: when.timezone, mode: '5-part', paused: true }).stop();
    } else if ('everySeconds' in when) {
      if (!Number.isSafeInteger(when.everySeconds) || when.everySeconds < 60 || when.everySeconds > 31536000) throw new Error('Interval must be 60..31536000 seconds');
    } else if (!('at' in when) || typeof when.at !== 'string' || !/Z$|[+-]\d\d:\d\d$/.test(when.at) || !Number.isFinite(Date.parse(when.at))) throw new Error('One-off time must include an explicit timezone/offset');
  }
  private exclusive<T>(fn: () => Promise<T>): Promise<T> {
    const result = this.tail.catch(() => {}).then(fn); this.tail = result; return result;
  }
  private save() { return atomicJson(this.file, { v: 1, schedules: this.list() }); }
  async create(input: Omit<Schedule, 'id' | 'runs' | 'enabled'>) {
    return this.exclusive(async () => {
      if (this.stopped || this.records.size >= 128) throw new Error('Schedule limit reached');
      const value: Schedule = { ...structuredClone(input), id: randomUUID(), runs: 0, enabled: false };
      delete value.running; delete value.next; delete value.last;
      this.validate(value);if(!this.available(value))throw new Error('Workflow was deleted or is unavailable');this.records.set(value.id, value);
      try { await this.save(); } catch (error) { this.records.delete(value.id); throw error; }
      this.changed(value); return structuredClone(value);
    });
  }
  control(id: string, enabled: boolean) {
    return this.exclusive(async () => {
      if (this.stopped) throw new Error('Scheduler is stopped');
      const value = this.records.get(id); if (!value) throw new Error('Unknown schedule');
      if(enabled && !this.available(value))throw new Error('Workflow was deleted or is unavailable');
      if (enabled && value.runs >= value.maxRuns) throw new Error('Schedule run limit reached');
      const updated = structuredClone(value); updated.enabled = enabled; delete updated.next;
      if (enabled) updated.next = this.next(updated)?.toISOString();
      if (enabled && !updated.next) throw new Error('No future occurrence; missed executions are not replayed');
      this.records.set(id, updated);
      try { await this.save(); } catch (error) { this.records.set(id, value); throw error; }
      this.arm(updated); this.changed(updated); return structuredClone(updated);
    });
  }
  revise(id:string, update: Pick<Schedule,'name'|'revision'|'inputs'> & {recipient?:string}) {
    return this.exclusive(async()=>{
      const value=this.records.get(id);if(!value)throw new Error('Unknown schedule');
      if(this.stopped || value.enabled || value.running)throw new Error('Pause and finish the current run before updating its revision');
      const revised={...value,...structuredClone(update)};this.validate(revised);if(!this.available(revised))throw new Error('Workflow was deleted or is unavailable');
      this.records.set(id,revised);try{await this.save();}catch(error){this.records.set(id,value);throw error;}
      this.changed(revised);return structuredClone(revised);
    });
  }
  remove(id: string) {
    return this.exclusive(async () => {
      const value = this.records.get(id); if (!value) throw new Error('Unknown schedule');
      if (value.running) throw new Error('Pause and finish/cancel the active run before deleting its schedule');
      this.records.delete(id); try { await this.save(); } catch (error) { this.records.set(id, value); throw error; }
      clearTimeout(this.timers.get(id)); this.timers.delete(id); this.changed({ ...value, enabled: false });
    });
  }
  private next(value: Schedule): Date | null {
    if ('at' in value.when) return Date.parse(value.when.at) > Date.now() && value.runs === 0 ? new Date(value.when.at) : null;
    if ('everySeconds' in value.when) return new Date(Date.now() + value.when.everySeconds * 1000);
    const cron = new Cron(value.when.cron, { timezone: value.when.timezone, mode: '5-part', paused: true });
    try { return cron.nextRun(); } finally { cron.stop(); }
  }
  private arm(value: Schedule) {
    clearTimeout(this.timers.get(value.id)); this.timers.delete(value.id);
    if (!value.enabled || !value.next || this.stopped) return;
    const due = value.next;
    const timer = setTimeout(() => {
      if (Date.parse(due) > Date.now()) { this.arm(value); return; }
      const task=this.fire(value.id,due).catch(()=>{ /* A failed checkpoint must not launch work. */ });
      this.active.add(task);void task.finally(()=>this.active.delete(task));
    }, Math.min(2147483647, Math.max(0, Date.parse(due) - Date.now())));
    timer.unref(); this.timers.set(value.id, timer);
  }
  private async fire(id: string, due: string) {
    let claimed: Schedule | undefined;
    await this.exclusive(async () => {
      const value = this.records.get(id);
      if (!value?.enabled || value.next !== due || this.stopped) return;
      const previous = structuredClone(value);
      if (value.running) value.last = { at: due, status: 'skipped_busy' };
      else { value.runs++; value.running = `claim:${id}:${due}`; claimed = structuredClone(value); }
      value.next = value.runs >= value.maxRuns ? undefined : this.next(value)?.toISOString();
      if (!value.next) value.enabled = false;
      try { await this.save(); } catch (error) { this.records.set(id, previous); claimed = undefined; throw error; }
      this.arm(value); this.changed(value);
    });
    if (!claimed || this.stopped) return;
    try {
      const run = await this.launch(claimed, `${id}:${due}`);
      await this.exclusive(async () => { const value = this.records.get(id)!; value.running = run.id; value.last = { at: due, status: 'running', runId: run.id }; await this.save(); this.changed(value); });
      const status = await run.done;
      await this.exclusive(async () => { const value = this.records.get(id)!; delete value.running; value.last = { at: due, status, runId: run.id }; if (status !== 'succeeded') { value.enabled = false; delete value.next; this.arm(value); } await this.save(); this.changed(value); });
    } catch (error) {
      await this.exclusive(async () => { const value = this.records.get(id)!; value.enabled = false; delete value.next; delete value.running; value.last = { at: due, status: 'failed', error: String(error).slice(0, 1000) }; this.arm(value); await this.save(); this.changed(value); });
    }
  }
  async settled() {await Promise.all([...this.active]);await this.tail.catch(()=>{});}
  async close() { this.stopped = true; for (const timer of this.timers.values()) clearTimeout(timer); this.timers.clear(); await this.tail.catch(()=>{}); }
}
