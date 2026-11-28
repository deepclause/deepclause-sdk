import {afterEach,describe,expect,it} from 'vitest';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';
import {WorkflowCatalog,type WorkflowDraft} from '../src/serve/workflows.js';
import type {WorkSpec} from '../src/work/index.js';
const roots:string[]=[];afterEach(async()=>{for(const root of roots.splice(0))await fs.rm(root,{recursive:true,force:true});});
const draft:WorkflowDraft={source:'script_file(helper, "scripts/helper.txt").\nrun("ok").',assets:[{path:'scripts/helper.txt',content:'version one'}]};
function spec(source:string):WorkSpec {if(source.includes('invalid'))throw new Error('Invalid workflow');return {hash:'test',status:'ready',harness:'example',diagnostics:[],snapshot:{source,scripts:[...source.matchAll(/script_file\s*\([^,]+,\s*"([^"]+)"/g)].map(match=>({path:match[1],sha256:'test'}))},shell:{kind:'workflow',system:'',welcome:'',hostTools:[],tools:[],workflows:[{name:'Example',goal:'run',inputs:[],outputs:[{name:'Result',type:'string'}]}]}};}
async function setup(validate=(source:string)=>Promise.resolve(spec(source))){const root=await fs.mkdtemp(path.join(os.tmpdir(),'dc-catalog-'));roots.push(root);const directory=path.join(root,'.pi/deepclause/serve/workflows');const catalog=new WorkflowCatalog(root,directory,validate,[]);await catalog.open();return {root,directory,catalog};}
describe('atomic immutable workflow catalog',()=>{
 it('pins supporting assets and retains old revisions across updates and restoration',async()=>{
  const {root,directory,catalog}=await setup();const first=await catalog.publish('example',undefined,draft);
  expect(first.snapshot.source).toContain(`versions/${first.revision}/assets/scripts/helper.txt`);
  expect(first.snapshot.source).not.toContain('script_file(helper, "scripts/helper.txt")');
  const asset=path.join(directory,'example','versions',first.revision,'assets/scripts/helper.txt');expect(await fs.readFile(asset,'utf8')).toBe('version one');
  const second=await catalog.publish('example',first.revision,{...draft,assets:[{path:'scripts/helper.txt',content:'version two'}]});expect(second.version).toBe(2);expect(await fs.readFile(asset,'utf8')).toBe('version one');
  expect((await catalog.read('example',first.revision)).draft.assets[0].content).toBe('version one');
  const restored=new WorkflowCatalog(root,directory,async source=>spec(source),[]);await restored.open();expect(restored.entries()[0]).toMatchObject({revision:second.revision,version:2});expect((await restored.versions('example')).map(item=>item.version)).toEqual([2,1]);
 });
 it('serializes commits and rejects stale bases and failed validation without replacing HEAD',async()=>{
  const {catalog}=await setup();const first=await catalog.publish('example',undefined,draft);
  const outcomes=await Promise.allSettled([catalog.publish('example',first.revision,{...draft,source:draft.source+'\na(1).'}),catalog.publish('example',first.revision,{...draft,source:draft.source+'\na(2).'})]);
  expect(outcomes.map(item=>item.status).sort()).toEqual(['fulfilled','rejected']);const active=catalog.current('example')!;
  await expect(catalog.publish('example',active.revision,{...draft,source:'invalid'})).rejects.toThrow('Invalid');expect(catalog.current('example')!.revision).toBe(active.revision);
  await expect(catalog.publish('escape',undefined,{...draft,assets:[{path:'../outside',content:'bad'}]})).rejects.toThrow('path');expect(catalog.current('escape')).toBeUndefined();
 });
 it('rejects a script reference outside the published asset set',async()=>{
  const {catalog}=await setup();
  // Exact bundle-relative literals are relocated to the immutable copy; a path
  // that was never captured as an asset cannot be, so publication fails closed.
  await expect(catalog.publish('example',undefined,{...draft,source:'script_file(helper, "scripts/never-captured.txt"). run("ok").'})).rejects.toThrow();
  expect(catalog.entries()).toEqual([]);
 });
 it('durably deletes catalog access without invalidating pinned assets or allowing late publication',async()=>{
  const {root,directory,catalog}=await setup();const first=await catalog.publish('example',undefined,draft);await catalog.remove('example');
  expect(catalog.entries()).toEqual([]);await expect(catalog.read('example',first.revision)).rejects.toThrow('deleted');await expect(catalog.publish('example',undefined,draft)).rejects.toThrow('deleted');
  expect(await fs.readFile(path.join(root,first.snapshot.scripts![0].path),'utf8')).toBe('version one');
  const reopened=new WorkflowCatalog(root,directory,async source=>spec(source),[]);await reopened.open();expect(reopened.entries()).toEqual([]);expect(reopened.isDeleted('example')).toBe(true);
 });
 it('persists bundled-workflow deletion and fails closed on a corrupt registry',async()=>{
  const {root,directory}=await setup();const catalog=new WorkflowCatalog(root,directory,async source=>spec(source),['Bundled']);await catalog.open();await catalog.hideDeployment('Bundled');
  const reopened=new WorkflowCatalog(root,directory,async source=>spec(source),['Bundled']);await reopened.open();expect(reopened.hiddenDeployment()).toEqual(['Bundled']);
  await fs.writeFile(path.join(path.dirname(directory),'workflow-registry.json'),'{"v":1,"deleted":["../bad"],"hidden":[]}');await expect(new WorkflowCatalog(root,directory,async source=>spec(source),[]).open()).rejects.toThrow('registry');
 });
 it('does not activate a cancelled validation',async()=>{
  let release!:()=>void;let entered!:()=>void;const enteredPromise=new Promise<void>(resolve=>entered=resolve);const barrier=new Promise<void>(resolve=>release=resolve);
  const {catalog}=await setup(async source=>{entered();await barrier;return spec(source);});const controller=new AbortController();const result=catalog.publish('example',undefined,draft,controller.signal);await enteredPromise;controller.abort();release();await expect(result).rejects.toThrow();expect(catalog.entries()).toEqual([]);
 });
});
