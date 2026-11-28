import {afterEach,expect,it} from 'vitest';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';
import {createHash} from 'node:crypto';
import {loadDeploymentBundles} from '../src/serve/workflow-bundles.js';
import type {WorkSpec} from '../src/work/index.js';

const roots:string[]=[];
afterEach(async()=>{for(const root of roots.splice(0))await fs.rm(root,{recursive:true,force:true});});
const hash=(text:string)=>createHash('sha256').update(text).digest('hex');
async function fixture(){
 const root=await fs.mkdtemp(path.join(os.tmpdir(),'dc-workflow-provenance-'));roots.push(root);
 const source='deployment source',own='workflow(_{name:"One",goal:"run",inputs:[],outputs:[]}). run.',policy='bp_authorize(_,_) .';
 const contents:Record<string,string>={'skills/one/workflow.dml':own,'lib/policy.dml':policy,'skills/one/helper.txt':'captured asset'};
 const link=(file:string)=>({path:file,sha256:hash(contents[file])});
 const manifest={v:1,generatedBy:'deepclause-harness',harnessSha256:hash(source),workflows:[{name:'One',source:link('skills/one/workflow.dml'),assets:[link('skills/one/helper.txt')],dependency:{...link('lib/policy.dml'),exports:['bp_authorize/2']}}]};
 contents['main.workflows.json']=JSON.stringify(manifest);
 for(const [file,content] of Object.entries(contents)){await fs.mkdir(path.dirname(path.join(root,file)),{recursive:true});await fs.writeFile(path.join(root,file),content);}
 const spec={shell:{kind:'agent',workflows:[{name:'One'}]},snapshot:{scripts:Object.keys(contents).map(link)}} as unknown as WorkSpec;
 const read=()=>loadDeploymentBundles(root,'main.dml',source,spec,path.join(root,'.pi/deepclause/serve'));
 return {root,source,spec,manifest,contents,read};
}
it('captures only explicit workflow source/assets and pins the original read-only policy subject',async()=>{
 const f=await fixture(),bundle=(await f.read()).get('One')!;
 expect(bundle.format).toBe('workflow-v1');expect(bundle.source).toContain('use_harness(workflow_support,version(');expect(bundle.source).toContain(f.contents['skills/one/workflow.dml']);expect(bundle.source).not.toContain(f.contents['lib/policy.dml']);
 expect(bundle.assets).toEqual([{path:'skills/one/helper.txt',content:'captured asset'}]);expect(bundle.modules).toHaveLength(1);expect(bundle.modules![0].source).toContain('bp_workflow_policy :- bp_authorize(workflow,"One")');expect(bundle.modules![0].hash).toBe(hash(bundle.modules![0].source));
 await fs.writeFile(path.join(f.root,'skills/one/helper.txt'),'changed');expect(bundle.assets[0].content).toBe('captured asset');await expect(f.read()).rejects.toThrow(/pinned|changed/);
});
it('fails closed on missing deployment pins, stale manifests and symlinked assets',async()=>{
 const f=await fixture();f.spec.snapshot!.scripts=f.spec.snapshot!.scripts!.filter(item=>item.path!=='skills/one/workflow.dml');await expect(f.read()).rejects.toThrow(/pinned/);
 const stale=await fixture();await expect(loadDeploymentBundles(stale.root,'main.dml','different source',stale.spec,path.join(stale.root,'.pi/deepclause/serve'))).rejects.toThrow(/stale/);
 const symlink=await fixture();await fs.unlink(path.join(symlink.root,'skills/one/helper.txt'));await fs.symlink(path.join(symlink.root,'lib/policy.dml'),path.join(symlink.root,'skills/one/helper.txt'));await expect(symlink.read()).rejects.toThrow();
});
it('never guesses ownership for flattened or explicit legacy shell deployments',async()=>{
 const f=await fixture();await fs.unlink(path.join(f.root,'main.workflows.json'));
 expect((await f.read()).size).toBe(0);
 f.spec.shell!.kind='workflow';expect((await loadDeploymentBundles(f.root,'main.dml','shell(_{kind:workflow}).',f.spec,path.join(f.root,'.pi/deepclause/serve'))).size).toBe(0);
 f.spec.snapshot!.scripts=[];expect((await loadDeploymentBundles(f.root,'main.dml','workflow(_{name:"One"}).',f.spec,path.join(f.root,'.pi/deepclause/serve'))).get('One')!.source).toBe('workflow(_{name:"One"}).');
});
