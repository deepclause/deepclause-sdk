import { afterEach, describe, expect, it } from 'vitest';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';
import { EventJournal, atomicJson } from '../src/serve/storage.js';
const dirs: string[] = [];
afterEach(async () => { for (const dir of dirs.splice(0)) await fs.rm(dir, { recursive: true, force: true }); });
async function directory() { const dir = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-serve-journal-')); dirs.push(dir); return dir; }
describe('serve event journal', () => {
  it('serializes concurrent flushes, redacts before memory/broadcast/disk, and pages replay', async () => {
    const file = path.join(await directory(), 'events.jsonl');
    const journal = new EventJournal(file, { capacity: 3, redact: ['private-text'] }); await journal.open();
    const seen: unknown[] = []; journal.subscribe(event => seen.push(event));
    const flushes: Promise<void>[] = [];
    for (let i = 0; i < 30; i++) {
      journal.append({ sessionId: i % 2 ? 'a' : 'b', kind: 'output', payload: { content: `private-text ${i}`, apiKey: 'secret' } });
      flushes.push(journal.flush());
    }
    await Promise.all(flushes);
    expect(journal.recent.map(event => event.seq)).toEqual([28, 29, 30]);
    const page = await journal.history(10, 3, 'a'); expect(page.map(event => event.seq)).toEqual([12, 14, 16]);
    expect(JSON.stringify(seen)).not.toContain('private-text');
    expect(await fs.readFile(file, 'utf8')).not.toContain('secret');
    await journal.close();
    const restored = new EventJournal(file, { capacity: 3 }); await restored.open();
    expect(restored.sequence).toBe(30); expect(restored.recent).toHaveLength(3);
    restored.append({ kind: 'next', payload: {} }); await restored.close();
  });
  it('physically purges one Agent while preserving concurrent appends, other history and cursor monotonicity',async()=>{
    const file=path.join(await directory(),'events.jsonl');const journal=new EventJournal(file);await journal.open();
    for(let i=0;i<20;i++)journal.append({sessionId:i%2 ? 'erase' : 'keep',kind:'runtime',payload:{content:i%2 ? 'PRIVATE_TEXT' : 'kept '+i}});
    const purge=journal.forgetSession('erase');journal.append({sessionId:'keep',kind:'runtime',payload:{content:'concurrent'}});await Promise.all([purge,journal.flush()]);
    const cursor=journal.sequence;journal.append({sessionId:'erase',kind:'late-callback',payload:'PRIVATE_TEXT'});
    expect(journal.sequence).toBe(cursor);expect(await journal.history(0,100,'erase')).toEqual([]);expect(journal.recent.some(record=>record.sessionId==='erase')).toBe(false);
    expect((await journal.history(0,100,'keep')).at(-1)?.payload).toEqual({content:'concurrent'});expect(await fs.readFile(file,'utf8')).not.toContain('PRIVATE_TEXT');
    await journal.close();const restored=new EventJournal(file);await restored.open();expect(restored.sequence).toBe(cursor);expect(restored.append({kind:'next',payload:{}}).seq).toBe(cursor+1);await restored.close();
  });
  it('recovers a partial tail and diagnoses malformed records', async () => {
    const file = path.join(await directory(), 'events.jsonl');
    await fs.writeFile(file, '{"v":1,"seq":1,"time":"now","kind":"ok","payload":{}}\nnot-json\n{"v":');
    const diagnostics: string[] = [];
    const journal = new EventJournal(file, { onDiagnostic: text => diagnostics.push(text) }); await journal.open();
    expect(diagnostics.join()).toContain('malformed');
    journal.append({ kind: 'after-recovery', payload: {} }); await journal.flush();
    expect((await journal.history(0, 10)).map(event => event.kind)).toEqual(['ok', 'after-recovery']); await journal.close();
  });
  it('writes atomic state and reports persistence failure without killing execution', async () => {
    const dir = await directory(); await atomicJson(path.join(dir, 'state.json'), { ok: true });
    expect(JSON.parse(await fs.readFile(path.join(dir, 'state.json'), 'utf8'))).toEqual({ ok: true });
    const journal = new EventJournal(path.join(dir, 'events.jsonl')); await journal.open();
    await fs.rm(journal.file); await fs.mkdir(journal.file);
    journal.append({ kind: 'still-live', payload: {} }); await journal.flush();
    expect(journal.persistenceAvailable).toBe(false); expect(journal.recent[0].kind).toBe('still-live'); await journal.close();
  });
});
