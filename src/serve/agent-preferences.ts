import * as fs from 'node:fs/promises';
import {atomicJson} from './storage.js';

/** Workspace-owned routing choice and content-free deletion tombstones. */
export class AgentPreferences {
  private state:{v:2;deleted:string[];pending:string[]}={v:2,deleted:[],pending:[]};
  private tail:Promise<void>=Promise.resolve();
  constructor(readonly file:string){}
  get deleted(){return new Set(this.state.deleted);}
  isDeleted(id:string){return this.state.deleted.includes(id);}
  get pending(){return [...this.state.pending];}
  async open(){
    let value:unknown;
    try{value=JSON.parse(await fs.readFile(this.file,'utf8'));}catch(error){if((error as NodeJS.ErrnoException).code==='ENOENT')return;throw error;}
    const record=value as {v:number;recipient?:unknown;deleted:string[];pending:string[]};
    const id=(value:unknown)=>typeof value==='string' && /^s_[a-f0-9]{32}$/.test(value);
    if(![1,2].includes(record?.v) || (record.v===1 && !(record.recipient===null || id(record.recipient))) || !Array.isArray(record.deleted) || !record.deleted.every(id) || !Array.isArray(record.pending) || !record.pending.every(value=>id(value) && record.deleted.includes(value)))throw new Error('Invalid Agent preferences/deletion registry; refusing to discard deletion state');
    this.state={v:2,deleted:record.deleted,pending:record.pending}; // Legacy workspace routing is intentionally discarded, never converted to a receiver grant.
  }
  private change(update:(value:typeof this.state)=>void){
    const task=this.tail.then(async()=>{const next=structuredClone(this.state);update(next);await atomicJson(this.file,next);this.state=next;});
    this.tail=task.catch(()=>{});return task;
  }
  private checkId(id:string){if(!/^s_[a-f0-9]{32}$/.test(id))throw new Error('Invalid Agent ID');}
  markDeleted(id:string){this.checkId(id);return this.change(value=>{if(!value.deleted.includes(id))value.deleted.push(id);if(!value.pending.includes(id))value.pending.push(id);});}
  completeDeletion(id:string){return this.change(value=>{value.pending=value.pending.filter(item=>item!==id);});}
}
