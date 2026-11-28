import * as fs from 'node:fs/promises';
import { createReadStream } from 'node:fs';
import { createInterface } from 'node:readline';
import * as path from 'node:path';
import { randomUUID } from 'node:crypto';
import type { EventRecord } from './protocol.js';

export async function atomicJson(file: string, value: unknown): Promise<void> {
  await fs.mkdir(path.dirname(file), { recursive: true, mode: 0o700 });
  const temporary = `${file}.${randomUUID()}.tmp`;
  try {
    await fs.writeFile(temporary, JSON.stringify(value, null, 2) + '\n', { mode: 0o600, flag: 'wx' });
    await fs.rename(temporary, file);
  } finally { await fs.rm(temporary, { force: true }); }
}

/** Single owner, single append queue. Not a transactional write-ahead log. */
export class EventJournal {
  private seq = 0;
  private buffer: EventRecord[] = [];
  private bufferSizes: number[] = [];
  private bufferBytes = 0;
  private pending: string[] = [];
  private pendingBytes = 0;
  private timer?: ReturnType<typeof setTimeout>;
  private writes: Promise<void> = Promise.resolve();
  private listeners = new Set<(event: EventRecord) => void>();
  private patterns: RegExp[];
  private failed = false;
  private closed = false;
  private suppressed = new Set<string>();
  suppressSessions(ids:Iterable<string>){for(const id of ids)this.suppressed.add(id);}
  constructor(readonly file: string, private readonly options: {
    capacity?: number; redact?: string[]; onDiagnostic?: (message: string) => void;
  } = {}) { this.patterns = (options.redact ?? []).map(pattern => new RegExp(pattern, 'g')); }

  async open(): Promise<void> {
    await fs.mkdir(path.dirname(this.file), { recursive: true, mode: 0o700 });
    await fs.appendFile(this.file, '', { mode: 0o600 });
    for await (const event of this.records()) {
      this.seq = Math.max(this.seq, event.seq);
      if(!event.sessionId || !this.suppressed.has(event.sessionId))this.retain(event);
    }
    // Terminate a partial tail, so the next append can always be read separately.
    const handle = await fs.open(this.file, 'r+');
    try {
      const { size } = await handle.stat();
      if (size) {
        const last = Buffer.alloc(1);
        await handle.read(last, 0, 1, size - 1);
        if (last[0] !== 10) await handle.write('\n', size);
      }
    } finally { await handle.close(); }
  }
  get sequence() { return this.seq; }
  get persistenceAvailable() { return !this.failed; }
  get recent(): EventRecord[] { return [...this.buffer]; }
  subscribe(listener: (event: EventRecord) => void): () => void {
    this.listeners.add(listener); return () => this.listeners.delete(listener);
  }
  sanitize(value: unknown, maxStringLength = 65536): unknown {
    // Serialized JSON also strips prototypes and rejects non-serializable payloads.
    return JSON.parse(JSON.stringify(value, (key, item: unknown) => {
      if (/^(authorization|api[_-]?key|access[_-]?token|refresh[_-]?token|password|secret)$/i.test(key)) return '[redacted]';
      if (typeof item === 'string') {
        let text = item;
        for (const pattern of this.patterns) text = text.replace(pattern, '[redacted]');
        return text.length > maxStringLength ? text.slice(0, maxStringLength) + '…[truncated]' : text;
      }
      return item;
    }));
  }
  append(event: Omit<EventRecord, 'seq' | 'time' | 'v'>): EventRecord {
    if (this.closed) throw new Error('Event journal is closed');
    if(event.sessionId && this.suppressed.has(event.sessionId))return {...event,payload:null,v:1,seq:this.seq,time:new Date().toISOString()};
    const record = { ...this.sanitize(event) as typeof event, v: 1 as const, seq: ++this.seq, time: new Date().toISOString() };
    const line = JSON.stringify(record);
    this.pending.push(line); this.pendingBytes += Buffer.byteLength(line);
    this.retain(record);
    for (const listener of this.listeners) listener(record);
    if (this.pending.length >= 200 || this.pendingBytes >= 256 * 1024) void this.flush();
    else if (!this.timer) this.timer = setTimeout(() => { this.timer = undefined; void this.flush(); }, 250);
    return record;
  }
  private retain(event: EventRecord) {
    this.buffer.push(event);
    const bytes = Buffer.byteLength(JSON.stringify(event));
    this.bufferSizes.push(bytes); this.bufferBytes += bytes;
    const capacity = this.options.capacity ?? 2000;
    while (this.buffer.length > capacity || this.bufferBytes > 8 * 1024 * 1024) {
      this.buffer.shift(); this.bufferBytes -= this.bufferSizes.shift()!;
    }
  }
  async *records(): AsyncGenerator<EventRecord> {
    const input = createReadStream(this.file, { encoding: 'utf8' });
    const lines = createInterface({ input, crlfDelay: Infinity });
    let malformed = 0;
    try {
      for await (const line of lines) {
        if (!line.trim()) continue;
        try {
          const event = JSON.parse(line) as EventRecord;
          if (event.v !== 1 || !Number.isSafeInteger(event.seq) || event.seq < 1 || typeof event.kind !== 'string') throw new Error('invalid envelope');
          yield event;
        } catch { malformed++; }
      }
    } finally { lines.close(); input.destroy(); }
    if (malformed) this.options.onDiagnostic?.(`Skipped ${malformed} malformed/incomplete journal record(s).`);
  }
  async history(after: number, limit: number, sessionId?: string, processId?: string): Promise<EventRecord[]> {
    await this.flush();
    const result: EventRecord[] = [];
    for await (const event of this.records()) {
      if ((event.sessionId && this.suppressed.has(event.sessionId)) || event.seq <= after || (sessionId && event.sessionId !== sessionId) || (processId && event.processId !== processId)) continue;
      result.push(event);
      if (result.length >= limit) break;
    }
    return result;
  }
  async flush(): Promise<void> {
    if (this.timer) { clearTimeout(this.timer); this.timer = undefined; }
    const lines = this.pending.splice(0); this.pendingBytes = 0;
    if (lines.length) this.writes = this.writes.then(async () => {
      try {
        await fs.appendFile(this.file, lines.join('\n') + '\n', 'utf8');
        this.failed = false;
      } catch (error) {
        this.failed = true;
        this.options.onDiagnostic?.(`Event persistence unavailable; execution continues: ${String(error)}`);
      }
    });
    await this.writes;
  }
  /** Serialize physical erasure with appends; preserve other Agents and SSE sequence IDs. */
  async forgetSession(id:string):Promise<void>{
    this.suppressed.add(id);
    this.append({kind:'session_deleted',payload:{id}});
    await this.flush();
    const task=this.writes.then(async()=>{
      const temporary=`${this.file}.${randomUUID()}.purge`;
      try{
        const output=await fs.open(temporary,'wx',0o600);
        try{for await(const record of this.records())if(record.sessionId!==id)await output.writeFile(JSON.stringify(record)+'\n');await output.sync();}finally{await output.close();}
        await fs.rename(temporary,this.file);
        const retained=this.buffer.filter(record=>record.sessionId!==id);this.buffer=[];this.bufferSizes=[];this.bufferBytes=0;for(const record of retained)this.retain(record);
      }catch(error){this.failed=true;throw error;}finally{await fs.rm(temporary,{force:true});}
    });
    this.writes=task.catch(()=>{});await task;
  }
  async close() { this.closed = true; await this.flush(); this.listeners.clear(); }
}
