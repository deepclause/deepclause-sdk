import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import { assertHarnessName } from '../repl/history.js';

/** Standalone SDK lookup. Read source only; never initialize/migrate either store. */
export async function readNamedHarness(workspace: string, name: string): Promise<string> {
  assertHarnessName(name);
  const stores = ['.deepclause/repl', '.pi/deepclause/repl'];
  async function locate(file: string): Promise<string | undefined> {
    let real: string;
    try { real = await fs.realpath(file); } catch (error) { if ((error as NodeJS.ErrnoException).code === 'ENOENT') return undefined; throw error; }
    const relative = path.relative(workspace, real);
    if (relative === '..' || relative.startsWith('..' + path.sep) || path.isAbsolute(relative)) throw new Error('Named harness files must stay inside the workspace');
    return real;
  }
  async function read(file: string): Promise<string | undefined> {
    const real = await locate(file); if (!real) return undefined;
    if ((await fs.stat(real)).size > 2 * 1024 * 1024) throw new Error('Named harness source exceeds 2 MiB');
    return fs.readFile(real, 'utf8');
  }
  for (const store of stores) {
    const directory = path.join(workspace, store, 'harnesses', name);
    const current = await read(path.join(directory, 'harness.dml'));
    if (current?.trim()) return current;
    const head = await read(path.join(directory, 'HEAD.json'));
    if (head) {
      const metadata = JSON.parse(head) as { version?: number };
      if (Number.isSafeInteger(metadata.version) && metadata.version! > 0) {
        const prefix = `${String(metadata.version).padStart(4, '0')}_`;
        const versions = await locate(path.join(directory, 'versions'));
        const files = versions ? await fs.readdir(versions) : [];
        const file = files.find(file => file.startsWith(prefix) && file.endsWith('.json'));
        const text = file ? await read(path.join(directory, 'versions', file)) : undefined;
        const snapshot = text ? JSON.parse(text) as { module?: string } : undefined;
        if (typeof snapshot?.module === 'string' && snapshot.module.trim()) return snapshot.module;
      }
    }
  }
  throw new Error(`No stored harness '${name}'. Searched ${stores.map(store => `${store}/harnesses/${name}`).join(' and ')}. Supply a DML file explicitly or check --workspace.`);
}
