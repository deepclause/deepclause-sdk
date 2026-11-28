import {createHash} from 'node:crypto';
import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import type {WorkSpec} from '../work/index.js';
import type {WorkflowDraft} from './workflows.js';
import {WorkspaceFiles} from './files.js';

const digest=(bytes:Uint8Array|string)=>createHash('sha256').update(bytes).digest('hex');
const MAX=1024*1024;
export interface DeploymentBundle extends WorkflowDraft {format:'workflow-v1';}
interface LinkedFile {path:string;sha256:string;}
interface ManifestEntry {name:string;source:LinkedFile;assets:LinkedFile[];dependency:LinkedFile & {exports:string[]};}

/** Reviewed build provenance, captured once at startup. Never guess a Prolog call graph. */
export async function loadDeploymentBundles(workspace:string,file:string|undefined,source:string,spec:WorkSpec,stateDir:string):Promise<Map<string,DeploymentBundle>>{
  const bundles=new Map<string,DeploymentBundle>();if(!file)return bundles;
  const resolvedFile=path.resolve(workspace,file),extension=path.extname(resolvedFile);
  const filename=resolvedFile.slice(0,extension ? -extension.length : undefined)+'.workflows.json';
  const stat=await fs.lstat(filename).catch(error=>{if(error.code==='ENOENT')return;throw error;});
  const files=new WorkspaceFiles(workspace,stateDir),relative=path.relative(workspace,filename).split(path.sep).join('/');
  const pinned=new Map((spec.snapshot?.scripts ?? []).map(script=>[script.path,script.sha256]));
  async function capture(link:LinkedFile,limit=MAX){
    if(!link || typeof link.path!=='string' || !/^[a-f0-9]{64}$/.test(link.sha256) || pinned.get(link.path)!==link.sha256)throw new Error('Workflow bundle files must be pinned by the deployment');
    const resolved=await files.resolve(link.path),info=await fs.stat(resolved.target);if(info.size>limit)throw new Error('Workflow bundle file exceeds limits');
    const bytes=await fs.readFile(resolved.target);if(digest(bytes)!==link.sha256)throw new Error('Workflow bundle file changed; assemble and explicitly restart before editing');return bytes.toString('utf8');
  }
  if(!stat){
    // A standalone single-workflow file is already an explicit ownership unit.
    // The strict native workflow loader still rejects legacy shell/Agent code.
    if(spec.shell?.kind==='workflow' && spec.shell.workflows.length===1 && /(?:^|\n)\s*workflow\s*\(/.test(source) && !/(?:^|\n)\s*shell\s*\(/.test(source)){
      if((spec.snapshot?.scripts?.length ?? 0)>64)throw new Error('Workflow bundle asset count exceeds limits');const assets=[];let size=0;for(const asset of spec.snapshot?.scripts ?? []){const content=await capture(asset,8*MAX);size+=Buffer.byteLength(content);if(size>8*MAX)throw new Error('Workflow bundle assets exceed limits');assets.push({path:asset.path,content});}bundles.set(spec.shell.workflows[0].name,{format:'workflow-v1',source,assets,modules:spec.snapshot?.modules});}
    return bundles;
  }
  const pinnedManifest=pinned.get(relative);if(!pinnedManifest)throw new Error('Workflow manifest is not linked by the deployment');
  const text=await capture({path:relative,sha256:pinnedManifest});const manifest=JSON.parse(text);
  if(manifest.v!==1 || manifest.generatedBy!=='deepclause-harness' || manifest.harnessSha256!==digest(source) || !Array.isArray(manifest.workflows) || manifest.workflows.length>128)throw new Error('Invalid or stale workflow bundle manifest');
  for(const entry of manifest.workflows as ManifestEntry[]){
    if(!entry || typeof entry.name!=='string' || bundles.has(entry.name) || !spec.shell?.workflows.some(flow=>flow.name===entry.name) || !Array.isArray(entry.assets) || entry.assets.length>64 || !Array.isArray(entry.dependency?.exports) || !entry.dependency.exports.length || entry.dependency.exports.length>128 || new Set(entry.dependency.exports).size!==entry.dependency.exports.length || entry.dependency.exports.some(item=>typeof item!=='string' || !/^bp_[a-zA-Z0-9_]+\/(?:[0-9]|[12][0-9]|3[0-2])$/.test(item) || item==='bp_workflow_policy/0'))throw new Error('Invalid workflow bundle entry');
    const own=await capture(entry.source),support=await capture(entry.dependency),exports=[...entry.dependency.exports,'bp_workflow_policy/0'].join(',');
    const dependencySource=`:- export([${exports}]).\nbp_workflow_policy :- bp_authorize(workflow,${JSON.stringify(entry.name)}).\n${support}`,hash=digest(dependencySource);
    const modules=[{id:'dcmod_workflow_support_'+hash.slice(0,16),name:'workflow_support',version:hash,hash,source:dependencySource}];
    const assets=[];let size=0;const assetPaths=new Set<string>();
    for(const asset of entry.assets){if(assetPaths.has(asset?.path))throw new Error('Duplicate workflow bundle asset');assetPaths.add(asset?.path);const content=await capture(asset,8*MAX);size+=Buffer.byteLength(content);if(size>8*MAX)throw new Error('Workflow bundle assets exceed limits');assets.push({path:asset.path,content});}
    bundles.set(entry.name,{format:'workflow-v1',source:`:- use_harness(workflow_support,version(${JSON.stringify(hash)}),[${exports}]).\n${own}`,assets,modules});
  }
  return bundles;
}
