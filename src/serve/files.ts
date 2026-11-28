import * as fs from 'node:fs/promises';
import { createWriteStream, constants } from 'node:fs';
import * as path from 'node:path';
import { randomUUID, createHash } from 'node:crypto';
import { Transform } from 'node:stream';
import { pipeline } from 'node:stream/promises';
import type { IncomingMessage, ServerResponse } from 'node:http';
import Busboy from '@fastify/busboy';

export class FileError extends Error { constructor(readonly status: number, message: string) { super(message); } }
const reject = (message: string): never => { throw new FileError(400, message); };
const privatePart = (part: string) => ['.git','.deepclause','.ssh','.gnupg','.aws','.npmrc','.netrc','.pypirc'].includes(part) || /\.(?:key|pem)$/i.test(part) || /^\.env(?:\.|$)/i.test(part) || /^(?:id_rsa|id_ed25519|credentials(?:\.json)?|auth\.json)$/i.test(part);
/** The same policy is used for browsing, uploads, inputs and output links. Not OS containment. */
export class WorkspaceFiles {
  constructor(readonly workspace: string, readonly stateDir: string) {}
  relative(value: unknown, root = false): string {
    if (typeof value !== 'string') return reject('Expected a workspace-relative path');
    if (value.length > 2048 || /[\x00-\x1f\x7f\\]/.test(value) || path.isAbsolute(value) || /^[A-Za-z][\w+.-]*:/.test(value)) reject('Expected a workspace-relative path');
    const parts = value.split('/');
    if ((!value && !root) || parts.some(p => p === '..' || privatePart(p))) reject('Private or escaping workspace path');
    const relative = path.posix.normalize(value || '.');
    const target = path.resolve(this.workspace, relative);
    if (target === this.stateDir || target.startsWith(this.stateDir + path.sep) || ['.pi/deepclause/repl','.pi/deepclause/serve'].some(root => relative===root || relative.startsWith(root+'/'))) reject('Private runtime state is not a workspace file');
    return relative;
  }
  async resolve(value: unknown, root = false) {
    const relative = this.relative(value, root);
    let target = this.workspace;
    for (const part of relative.split('/').filter(p => p && p !== '.')) {
      target = path.join(target, part);
      const stat = await fs.lstat(target).catch(() => { throw new FileError(404, 'Workspace file not found'); });
      if (stat.isSymbolicLink()) reject('Symbolic links (symlinks) are not supported');
    }
    const real = await fs.realpath(target);
    if (real !== target || !(real === this.workspace || real.startsWith(this.workspace + path.sep))) reject('Path escapes the workspace');
    return { relative, target };
  }
  async info(value: unknown) {
    const { relative, target } = await this.resolve(value);
    const stat = await fs.stat(target);
    if (!stat.isFile()) reject('Expected a regular workspace file');
    return { path: relative, name: path.basename(relative), size: stat.size };
  }
  async list(value: unknown = '', offset = 0) {
    if (!Number.isSafeInteger(offset) || offset < 0 || offset > 10000) reject('Invalid directory offset');
    const { relative, target } = await this.resolve(value, true);
    if (!(await fs.stat(target)).isDirectory()) reject('Expected a directory');
    const entries: Array<{ path: string; name: string; directory: boolean; size?: number }> = [];
    const dir = await fs.opendir(target);
    let scanned = 0;
    for await (const item of dir) {
      if (++scanned > 10000) throw new FileError(413, 'Directory exceeds 10,000 entries; choose a narrower directory');
      if (item.isSymbolicLink() || (!item.isDirectory() && !item.isFile())) continue;
      const child = relative === '.' ? item.name : relative + '/' + item.name;
      try { this.relative(child); } catch { continue; }
      entries.push({ path: child, name: item.name, directory: item.isDirectory() });
    }
    entries.sort((a, b) => Number(b.directory) - Number(a.directory) || a.name.localeCompare(b.name));
    return { path: relative === '.' ? '' : relative, entries: entries.slice(offset, offset + 200), ...(entries.length > offset + 200 ? { next: offset + 200 } : {}) };
  }
  async snapshotInputs(values: Record<string,unknown>, names: string[]) {
    const inputs=structuredClone(values), snapshots: Array<{name:string;original:string;path:string;sha256:string;size:number}>=[];
    if(!names.length)return {inputs,snapshots};
    const relative=`.pi/deepclause/artifacts/inputs/${randomUUID()}`;
    let directory=this.workspace;
    for(const part of relative.split('/')){
      directory=path.join(directory,part);await fs.mkdir(directory,{mode:0o700}).catch(error=>{if(error.code!=='EEXIST')throw error;});
      const stat=await fs.lstat(directory);if(!stat.isDirectory() || stat.isSymbolicLink())reject('Input snapshot directories must not be symlinks');
    }
    let total=0;
    try {
      for(const [index,name] of names.entries()){
        const source=await this.resolve(values[name]);const handle=await fs.open(source.target,constants.O_RDONLY|constants.O_NOFOLLOW);
        const filename=`${index}-${path.basename(source.relative)}`;const destination=path.join(directory,filename);const digest=createHash('sha256');let size=0;
        try{
          if(!(await handle.stat()).isFile())reject('Expected a regular input file');
          const bound=new Transform({transform(chunk:Buffer,_encoding,callback){size+=chunk.length;total+=chunk.length;if(total>128*1024*1024){callback(new FileError(413,'Run file inputs exceed 128 MiB'));return;}digest.update(chunk);callback(null,chunk);}});
          await pipeline(handle.createReadStream({autoClose:false}),bound,createWriteStream(destination,{flags:'wx',mode:0o400}));
        }finally{await handle.close();}
        const selected=`${relative}/${filename}`;inputs[name]=selected;snapshots.push({name,original:source.relative,path:selected,sha256:digest.digest('hex'),size});
      }
      return {inputs,snapshots};
    }catch(error){await fs.rm(directory,{recursive:true,force:true});throw error;}
  }
  async preview(value: unknown) {
    const {target}=await this.resolve(value);
    const handle=await fs.open(target,constants.O_RDONLY|constants.O_NOFOLLOW);
    try {
      const stat=await handle.stat(); if(!stat.isFile()) reject('Expected a regular file');
      const buffer=Buffer.alloc(Math.min(stat.size,65536)); await handle.read(buffer,0,buffer.length,0);
      return {text:buffer.includes(0) ? null : buffer.toString('utf8'),truncated:stat.size>65536,size:stat.size};
    } finally {await handle.close();}
  }
  async download(value: unknown, response: ServerResponse) {
    const { relative, target } = await this.resolve(value);
    const handle = await fs.open(target, constants.O_RDONLY | constants.O_NOFOLLOW);
    try {
      const stat = await handle.stat();
      if (!stat.isFile()) reject('Expected a regular workspace file');
      if (stat.size > 128 * 1024 * 1024) throw new FileError(413, 'Download exceeds 128 MiB');
      response.writeHead(200, { 'content-type': 'application/octet-stream', 'content-disposition': `attachment; filename="download"; filename*=UTF-8''${encodeURIComponent(path.basename(relative)).replace(/'/g, '%27')}`, 'content-length': stat.size, 'cache-control': 'no-store', 'content-security-policy': "default-src 'none'; sandbox" });
      if(stat.size===0){response.end();return;}
      let sent=0;const expected=stat.size;
      const bound=new Transform({transform(chunk:Buffer,_encoding,callback){sent+=chunk.length;callback(null,chunk);},flush(callback){callback(sent===expected ? undefined : new FileError(409,'File changed while downloading'));}});
      await pipeline(handle.createReadStream({ autoClose: false,start:0,end:expected-1 }),bound,response);
    } finally { await handle.close(); }
  }
  private uploading=0;
  async upload(request: IncomingMessage) {
    if(this.uploading>=3)throw new FileError(429,'Too many concurrent uploads');
    this.uploading++;
    try {return await this.uploadInner(request);}finally{this.uploading--;}
  }
  private async uploadInner(request: IncomingMessage) {
    const root = '.pi/deepclause/uploads';
    // Create and check each ancestor: never follow a user-provided symlink on writes.
    let target = this.workspace;
    for (const part of root.split('/')) {
      target = path.join(target, part); await fs.mkdir(target, { mode: 0o700 }).catch(e => { if (e.code !== 'EEXIST') throw e; });
      const stat = await fs.lstat(target); if (!stat.isDirectory() || stat.isSymbolicLink()) reject('Upload directories must not be symlinks');
    }
    // Bound retained uploads as well as each request.
    if ((await fs.readdir(target)).length + this.uploading > 128) throw new FileError(413, 'Upload limit reached (128); remove unused uploads from the workspace');
    const directory = path.join(target, randomUUID()); await fs.mkdir(directory, { mode: 0o700 });
    let filename = '', count = 0, failure: Error | undefined;
    const tasks: Promise<unknown>[] = [],streams=new Set<import('node:stream').Readable>();
    try {
      if (!request.headers['content-type']?.startsWith('multipart/form-data')) throw new FileError(415,'Use multipart/form-data');
      const parser = new Busboy({ headers: { ...request.headers, 'content-type':request.headers['content-type'] },  limits: { files: 1, fields: 0, parts: 1, fileSize: 25 * 1024 * 1024, headerPairs: 100 } });
      parser.on('error',error=>{for(const stream of streams)stream.destroy(error instanceof Error ? error : new Error(String(error)));});
      parser.on('file', (_field, stream, supplied) => {
        streams.add(stream);stream.once('close',()=>streams.delete(stream));
        count++;const characters=Array.from(path.basename(supplied.replace(/\\/g,'/')).replace(/[^\p{L}\p{N}._ -]/gu,'_')).slice(0,160);
        while(Buffer.byteLength(characters.join(''))>160)characters.pop();filename=characters.join('') || 'upload';
        if (privatePart(filename) || filename === '.' || filename === '..') filename = 'upload';
        stream.on('limit', () => { failure = new FileError(413, 'Upload exceeds 25 MiB'); });
        // Attach a rejection handler immediately: parsing and writing happen concurrently.
        tasks.push(pipeline(stream, createWriteStream(path.join(directory, filename), { flags: 'wx', mode: 0o600 })).catch(error => { failure = error; }));
      });
      for (const name of ['filesLimit', 'fieldsLimit', 'partsLimit']) parser.on(name, () => { failure = new FileError(413, 'Upload exactly one file'); });
      let bytes = 0;
      const bound = (chunk: Buffer) => { bytes += chunk.length; if (bytes > 26 * 1024 * 1024) parser.destroy(new FileError(413, 'Upload request exceeds 26 MiB')); };
      request.on('data', bound);
      try { await pipeline(request, parser); } finally { request.off('data', bound); }
      await Promise.all(tasks);
      if (failure) throw failure;
      if (count !== 1) reject('Upload exactly one file');
      return await this.info(path.relative(this.workspace, path.join(directory, filename)).split(path.sep).join('/'));
    } catch (error) {for(const stream of streams)stream.destroy(error instanceof Error ? error : new Error(String(error)));await Promise.all(tasks);await fs.rm(directory,{recursive:true,force:true});throw error;}
  }
}
