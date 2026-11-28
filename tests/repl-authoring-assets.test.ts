import {describe,it,expect} from 'vitest';
import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import * as os from 'node:os';
import {createHarnessRepl} from '../src/repl/index.js';

describe('Develop linked-asset commits',()=>{
 it('versions and activates asset-only transactions, without claiming rollback undoes file writes',async()=>{
  const root=await fs.mkdtemp(path.join(os.tmpdir(),'dc-asset-commit-'));
  const activations:Array<number|undefined>=[];
  const repl=await createHarnessRepl({workspacePath:root,harness:'asset_test',autoLoadHarness:false,history:{dir:'.pi/deepclause/repl'},backend:{complete:async()=>{throw new Error('No model calls expected');}},onHarnessCommit:async version=>{activations.push(version);}});
  try{
   await fs.writeFile(path.join(root,'helper.py'),'print("one")\n');
   await repl.session.beginTurn();await repl.session.assertMany('script_file(helper,"helper.py"). value("ok").');
   const first=await repl.session.endTurn();expect(first.committed).toBe(true);expect(activations).toHaveLength(1);
   await repl.session.beginTurn();await repl.session.writeFile('helper.py','print("two")\n');
   const second=await repl.session.endTurn();expect(second.committed).toBe(true);expect(activations).toHaveLength(2);expect(activations[1]).toBeGreaterThan(activations[0]!);
   await repl.session.beginTurn();expect((await repl.session.endTurn()).committed).toBe(false);expect(activations).toHaveLength(2);
   await repl.session.beginTurn();await repl.session.writeFile('helper.py','print("external effect")\n');await repl.session.rollbackTurn();
   expect(await fs.readFile(path.join(root,'helper.py'),'utf8')).toContain('external effect');expect(activations).toHaveLength(2);
   expect(await fs.readdir(root)).not.toContain('.deepclause');
  }finally{await repl.dispose();await fs.rm(root,{recursive:true,force:true});}
 },30000);
});
