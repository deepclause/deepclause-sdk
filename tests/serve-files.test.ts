import {describe,it,expect} from 'vitest';
import * as fs from 'node:fs/promises';
import {appendFileSync} from 'node:fs';
import * as os from 'node:os';
import * as path from 'node:path';
import {PassThrough,Writable} from 'node:stream';
import type {IncomingMessage,ServerResponse} from 'node:http';
import {WorkspaceFiles} from '../src/serve/files.js';

async function fixture(run:(files:WorkspaceFiles,root:string)=>Promise<void>){const root=await fs.mkdtemp(path.join(os.tmpdir(),'dc-file-boundaries-'));try{await run(new WorkspaceFiles(root,path.join(root,'.pi/deepclause/serve')),root);}finally{await fs.rm(root,{recursive:true,force:true});}}
async function ready(request:PassThrough){const end=Date.now()+2000;while(!request.listenerCount('data')){if(Date.now()>end)throw new Error('Upload did not start');await new Promise(resolve=>setTimeout(resolve,5));}}
function multipart(name:string){const request=new PassThrough();(request as unknown as IncomingMessage).headers={'content-type':'multipart/form-data; boundary=test'};return {request,header:`--test\r\nContent-Disposition: form-data; name="file"; filename="${name}"\r\nContent-Type: text/plain\r\n\r\n`};}

describe('serve workspace file stream boundaries',()=>{
 it('finishes and cleans up an aborted partial upload instead of stranding a writer',async()=>fixture(async(files,root)=>{
  const {request,header}=multipart('partial.txt');const upload=files.upload(request as unknown as IncomingMessage);const rejected=expect(upload).rejects.toThrow('test abort');
  await ready(request);request.write(header+'partial data');request.destroy(new Error('test abort'));await rejected;
  expect(await fs.readdir(path.join(root,'.pi/deepclause/uploads'))).toEqual([]);
 }),10000);
 it('bounds UTF-8 upload basenames in bytes without splitting Unicode characters',async()=>fixture(async(files,root)=>{
  const {request,header}=multipart('a'+'文'.repeat(200)+'.txt');const upload=files.upload(request as unknown as IncomingMessage);
  await ready(request);request.end(header+'body\r\n--test--\r\n');const file=await upload;
  expect(Buffer.byteLength(file.name!)).toBeLessThanOrEqual(160);expect(await fs.readFile(path.join(root,file.path),'utf8')).toBe('body');
 }),10000);
 it('does not stream appended bytes beyond the advertised attachment length',async()=>fixture(async(files,root)=>{
  const file=path.join(root,'growing.txt');await fs.writeFile(file,'original');const chunks:Buffer[]=[];
  const response=new Writable({write(chunk,_encoding,callback){chunks.push(Buffer.from(chunk));callback();}}) as Writable & {writeHead:(status:number,headers:Record<string,unknown>)=>void};
  response.writeHead=(_status,headers)=>{expect(headers['content-length']).toBe(8);appendFileSync(file,' appended after stat');};
  await files.download('growing.txt',response as unknown as ServerResponse);
  expect(Buffer.concat(chunks).toString()).toBe('original');expect(await fs.readFile(file,'utf8')).toContain('appended');
 }),10000);
});
