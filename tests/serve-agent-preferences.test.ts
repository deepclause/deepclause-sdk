import {describe,it,expect} from 'vitest';
import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import * as os from 'node:os';
import {AgentPreferences} from '../src/serve/agent-preferences.js';
describe('durable Agent deletion preferences and legacy routing migration',()=>{
 it('discards legacy workspace defaults, remembers interrupted erasure and fails closed on corruption',async()=>{
  const root=await fs.mkdtemp(path.join(os.tmpdir(),'dc-agent-prefs-'));const file=path.join(root,'agents.json'),id='s_'+'a'.repeat(32);
  try{
   await fs.writeFile(file,JSON.stringify({v:1,recipient:id,deleted:[],pending:[]}));
   const prefs=new AgentPreferences(file);await prefs.open();await prefs.markDeleted(id);expect(prefs.pending).toEqual([id]);expect(JSON.parse(await fs.readFile(file,'utf8'))).toEqual({v:2,deleted:[id],pending:[id]});
   const restored=new AgentPreferences(file);await restored.open();expect(restored.isDeleted(id)).toBe(true);expect(restored.pending).toEqual([id]);await restored.completeDeletion(id);
   const completed=new AgentPreferences(file);await completed.open();expect(completed.isDeleted(id)).toBe(true);expect(completed.pending).toEqual([]);
   await fs.writeFile(file,'{"v":2}');await expect(new AgentPreferences(file).open()).rejects.toThrow('refusing');
  }finally{await fs.rm(root,{recursive:true,force:true});}
 });
});
