import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import { createHash, randomUUID } from 'node:crypto';
import { atomicJson } from './storage.js';
import type { WorkSpec, WorkSnapshot } from '../work/index.js';
import type { ShellWorkflow } from '../types.js';

export interface WorkflowDraft {
  format?:'workflow-v1';
  modules?:import('../repl/session.js').HarnessModuleSource[];
  source: string;
  assets: Array<{ path: string; content: string }>;
  authorVersion?: number;
  agentId?: string;
}
export interface WorkflowRevision {
  id: string; version: number; revision: string; digest: string; createdAt: string;
  entries: ShellWorkflow[]; snapshot: WorkSnapshot; draft: WorkflowDraft;
}
const hash = (text: string) => createHash('sha256').update(text).digest('hex');
export const workflowId = (id: string) => { if (!/^[a-z][a-z0-9_]{0,63}$/.test(id)) throw new Error('Workflow ID must be lowercase letters, digits or underscores (max 64)'); return id; };
const literal = (text: string) => JSON.stringify(text);
const assetPattern = (text: string) => text.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
/**
 * Rewrite links to the bundle's own files into the immutable revision copy.
 *
 * Publishing moves assets out of the author's draft into a version directory.
 * A workflow that names one of its own files by its bundle-relative path —
 * `script_file(Name, "scripts/fetch.py")` or `exec(bash(argv:["python3","scripts/fetch.py"]))` —
 * must keep working after that move, so every exact literal equal to a linked
 * asset path is resolved to the published path. Prose and longer strings are
 * untouched: only a literal whose whole value is the asset path is rewritten.
 */
export function relocateAssetReferences(source: string, assets: ReadonlyArray<{ path: string; published: string }>): string {
  let out = source;
  for (const asset of assets) {
    for (const value of [asset.path, `./${asset.path}`]) {
      if (!value) continue;
      const double = assetPattern(value), single = assetPattern(value.replace(/'/g, "''"));
      const quotedAtom = `'${asset.published.replace(/'/g, "''")}'`;
      out = out.replace(new RegExp(`(script_file\\([^,]+,\\s*)("${double}"|'${single}')(\\s*\\))`, 'g'), (_match, start, _path, end) => start + literal(asset.published) + end);
      out = out.replace(new RegExp(`"${double}"`, 'g'), literal(asset.published));
      out = out.replace(new RegExp(`'${single}'`, 'g'), quotedAtom);
    }
  }
  return out;
}

/** Single-host publication index. HEAD is the sole activation point; versions/assets are write-once. */
export class WorkflowCatalog {
  private heads = new Map<string, WorkflowRevision>();
  private tail: Promise<unknown> = Promise.resolve();
  private deleted=new Set<string>();
  private hidden=new Set<string>();
  private get registryFile(){return path.join(path.dirname(this.directory),'workflow-registry.json');}
  isDeleted(id:string){return this.deleted.has(id);}
  has(id:string){return this.heads.has(id);}
  hiddenDeployment(){return [...this.hidden];}
  private async saveRegistry(deleted=this.deleted,hidden=this.hidden){await atomicJson(this.registryFile,{v:1,deleted:[...deleted],hidden:[...hidden]});}
  /** Tombstone first. Pinned run assets remain private and immutable, never executable via the catalog. */
  remove(id:string){
    workflowId(id);
    const job=this.tail.catch(()=>{}).then(async()=>{const deleted=new Set(this.deleted).add(id);await this.saveRegistry(deleted);this.deleted=deleted;this.heads.delete(id);await fs.rm(path.join(this.directory,id,'HEAD.json'),{force:true});});
    this.tail=job;return job;
  }
  hideDeployment(name:string){
    if(!this.reserved.includes(name))throw new Error('Unknown bundled workflow');
    const job=this.tail.catch(()=>{}).then(async()=>{const hidden=new Set(this.hidden).add(name);await this.saveRegistry(this.deleted,hidden);this.hidden=hidden;});this.tail=job;return job;
  }
  constructor(readonly workspace: string, readonly directory: string, private readonly validate: (source: string, assets: readonly string[],modules?:WorkflowDraft['modules'],workflowOnly?:boolean) => Promise<WorkSpec>, private readonly reserved: string[]) {}
  list() { return [...this.heads.values()].map(({ draft: _draft, snapshot: _snapshot, ...view }) => structuredClone(view)); }
  entries() { return [...this.heads.values()].flatMap(item => item.entries.map(entry => ({ ...entry, revision: item.revision, workflowId: item.id, version: item.version,editable:item.draft.format==='workflow-v1' }))); }
  current(id: string) { const value=this.heads.get(workflowId(id)); return value ? structuredClone(value) : undefined; }
  async versions(id: string) {
    workflowId(id); if(!this.heads.has(id)) throw new Error('Unknown workflow');
    const names=await fs.readdir(path.join(this.directory,id,'versions'));
    const versions=[];
    for(const revision of names.filter(name=>/^[a-f0-9]{32}$/.test(name)).slice(-200)) {
      try {const value=await this.readRevision(id,revision);versions.push({version:value.version,revision:value.revision,createdAt:value.createdAt,entries:value.entries.map(entry=>entry.name),authorVersion:value.draft.authorVersion});}catch(error){if((error as NodeJS.ErrnoException).code!=='ENOENT')throw error;}
    }
    return versions.sort((a,b)=>b.version-a.version);
  }
  async read(id: string, revision?: string): Promise<WorkflowRevision> {
    workflowId(id);
    if(this.deleted.has(id))throw new Error('Workflow was deleted');
    const head = this.heads.get(id); if (!head) throw new Error('Unknown workflow');
    if (!revision || revision === head.revision) return structuredClone(head);
    if (!/^[a-f0-9]{32}$/.test(revision)) throw new Error('Invalid workflow revision');
    return this.readRevision(id, revision);
  }
  private async readRevision(id: string, revision: string): Promise<WorkflowRevision> {
    const value = JSON.parse(await fs.readFile(path.join(this.directory, id, 'versions', revision, 'version.json'), 'utf8')) as WorkflowRevision;
    if (value.id !== id || value.revision !== revision || !Array.isArray(value.entries) || !value.snapshot?.source || value.digest !== hash(JSON.stringify(value.draft))) throw new Error('Corrupt workflow version');
    return value;
  }
  async open() {
    await fs.mkdir(this.directory, { recursive: true, mode: 0o700 });
    try{
      const registry=JSON.parse(await fs.readFile(this.registryFile,'utf8'));
      if(registry.v!==1 || !Array.isArray(registry.deleted) || !Array.isArray(registry.hidden) || registry.deleted.some((id:unknown)=>typeof id!=='string' || !/^[a-z][a-z0-9_]{0,63}$/.test(id)) || registry.hidden.some((name:unknown)=>typeof name!=='string' || !name || name.length>120))throw new Error('Invalid workflow deletion registry');
      this.deleted=new Set(registry.deleted);this.hidden=new Set(registry.hidden);
    }catch(error){if((error as NodeJS.ErrnoException).code!=='ENOENT')throw error;}
    for (const entry of await fs.readdir(this.directory, { withFileTypes: true })) {
      if (entry.isSymbolicLink() || !entry.isDirectory()) throw new Error('Invalid workflow store entry');
      const id = workflowId(entry.name);
      if(this.deleted.has(id))continue;
      let head: { revision: string };
      try { head = JSON.parse(await fs.readFile(path.join(this.directory, id, 'HEAD.json'), 'utf8')); }
      catch (error) { if ((error as NodeJS.ErrnoException).code === 'ENOENT') continue; throw error; }
      if (!/^[a-f0-9]{32}$/.test(head.revision)) throw new Error('Corrupt workflow HEAD');
      this.heads.set(id, await this.readRevision(id, head.revision));
    }
    this.checkNames([...this.heads.values()]);
  }
  private checkNames(items: Array<Pick<WorkflowRevision, 'entries'>>) {
    const seen = new Set(this.reserved.filter(name=>!this.hidden.has(name)));
    for (const item of items) for (const entry of item.entries) {
      if (seen.has(entry.name)) throw new Error(`Workflow name already exists: ${entry.name}`);
      seen.add(entry.name);
    }
    if (seen.size > 128) throw new Error('Workflow catalog limit reached');
  }
  publish(id: string, expected: string | undefined, draft: WorkflowDraft, signal?: AbortSignal): Promise<WorkflowRevision> {
    const result = this.tail.catch(() => {}).then(() => this.publishInner(id, expected, structuredClone(draft), signal));
    this.tail = result; return result;
  }
  private async publishInner(id: string, expected: string | undefined, draft: WorkflowDraft, signal?: AbortSignal) {
    signal?.throwIfAborted();
    workflowId(id);
    if(this.deleted.has(id))throw new Error('Workflow was deleted; create a new workflow instead');
    const previous = this.heads.get(id);
    if (previous?.revision !== expected) throw new Error('Workflow changed in another authoring Agent; reopen the current version before committing');
    if (Buffer.byteLength(draft.source) > 1024 * 1024 || draft.assets.length > 64 || draft.assets.reduce((sum, asset) => sum + Buffer.byteLength(asset.content), 0) > 8 * 1024 * 1024) throw new Error('Workflow bundle exceeds size limits');
    if((draft.modules?.length ?? 0)>16 || Buffer.byteLength(JSON.stringify(draft.modules ?? []))>1024*1024)throw new Error('Workflow dependencies exceed limits');
    const digest = hash(JSON.stringify(draft));
    if (digest === previous?.digest) return structuredClone(previous);
    const revision = randomUUID().replace(/-/g, '');
    const root = path.join(this.directory, id, 'versions', revision);
    await fs.mkdir(root, { recursive: true, mode: 0o700 });
    let source = draft.source;
    try {
      const seen = new Set<string>(), publishedPaths=new Set<string>(), relocations: Array<{path:string;published:string}> = [];
      for (const asset of draft.assets) {
        if (!asset.path || asset.path.length > 1024 || /[\x00-\x1f\\]/.test(asset.path) || path.isAbsolute(asset.path) || asset.path.split('/').some(p => !p || p === '.' || p === '..') || seen.has(asset.path)) throw new Error('Invalid linked asset path');
        seen.add(asset.path);
        const destination = path.join(root, 'assets', asset.path);
        await fs.mkdir(path.dirname(destination), { recursive: true, mode: 0o700 });
        await fs.writeFile(destination, asset.content, { flag: 'wx', mode: 0o400 });
        const relative = path.relative(this.workspace, destination).split(path.sep).join('/');
        if(path.isAbsolute(relative) || relative.split('/').includes('..'))throw new Error('Linked workflow assets require a state directory inside the workspace');
        publishedPaths.add(relative);relocations.push({path:asset.path,published:relative});
      }
      source = relocateAssetReferences(source, relocations);
      const spec = await this.validate(source,[...publishedPaths],draft.modules,draft.format==='workflow-v1');
      if (spec.status !== 'ready' || !spec.shell || spec.shell.kind !== 'workflow' || !spec.snapshot) throw new Error('A valid workflow shell is required');
      if((spec.snapshot.scripts ?? []).some(script=>!publishedPaths.has(script.path)))throw new Error('Every script_file must resolve to an immutable published asset');
      this.checkNames([...this.heads.values()].filter(item => item.id !== id).concat([{ entries: spec.shell.workflows } as WorkflowRevision]));
      const value: WorkflowRevision = { id, version: (previous?.version ?? 0) + 1, revision, digest, createdAt: new Date().toISOString(), entries: spec.shell.workflows, snapshot: spec.snapshot, draft };
      await atomicJson(path.join(root, 'version.json'), value);
      signal?.throwIfAborted();
      await atomicJson(path.join(this.directory, id, 'HEAD.json'), { revision }); // Atomic publication; validation never runs an entry.
      this.heads.set(id, value);
      return structuredClone(value);
    } catch (error) { await fs.rm(root, { recursive: true, force: true }); throw error; }
  }
}

export function workflowSeed(name: string) {
  if (!name.trim() || name.length > 120 || /[\x00-\x1f]/.test(name)) throw new Error('Workflow name must be 1..120 printable characters');
  return `workflow(_{name:${literal(name)},goal:"run",inputs:[_{name:"Request",type:string}],outputs:[_{name:"Result",type:string}]}).\nrun(Request,Result) :- Result=Request.\n`;
}
