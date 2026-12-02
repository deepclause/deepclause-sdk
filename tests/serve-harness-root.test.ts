import { afterEach, describe, expect, it } from 'vitest';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';
import { startServe } from '../src/serve/server.js';

const roots: string[] = [];
const servers: Awaited<ReturnType<typeof startServe>>[] = [];
afterEach(async () => {
  for (const server of servers.splice(0)) await server.close();
  for (const root of roots.splice(0)) await fs.rm(root, { recursive: true, force: true });
});
async function directory(prefix: string) { const value = await fs.mkdtemp(path.join(os.tmpdir(), prefix)); roots.push(value); return value; }
const source = `script_file(greet_py, ".pi/deepclause/scripts/greet.py").
workflow(_{name:"Greet",goal:"greet",inputs:[_{name:"Text",type:string}],outputs:[_{name:"Out",type:string}]}).
greet(Text,Out) :- atomic_list_concat(["python3", ${JSON.stringify('.pi/deepclause/scripts/greet.py')}], " "), exec(bash(command:"python3 .pi/deepclause/scripts/greet.py "), R), get_dict(exitCode,R,0), get_dict(stdout,R,Out0), atom_string(Out0, Out).
shell(_{kind:agent,system:"Provisioned",host_tools:[],tools:[],workflows:[_{name:"Greet",goal:"greet",inputs:[_{name:"Text",type:string}],outputs:[_{name:"Out",type:string}]}]}).
`;
async function deployment() {
  const root = await directory('dc-harness-root-');
  const deploy = path.join(root, '.pi', 'deepclause');
  await fs.mkdir(path.join(deploy, 'scripts'), { recursive: true });
  await fs.writeFile(path.join(deploy, 'harness.dml'), source);
  await fs.writeFile(path.join(deploy, 'scripts', 'greet.py'), 'print("hello")\n');
  await fs.writeFile(path.join(deploy, 'notes.txt'), 'not provisioned\n');
  await fs.mkdir(path.join(deploy, 'serve'));
  await fs.writeFile(path.join(deploy, 'serve', 'state.json'), '{}');
  return root;
}

describe('--harness-root provisioning', () => {
  it('provisions a clean workspace and serves the copied deployment', async () => {
    const repository = await deployment();
    const workspace = await directory('dc-clean-ws-');
    const server = await startServe({ workspace, file: '.pi/deepclause/harness.dml', harnessRoot: repository,
      port: 0, model: 'test', provider: 'openai', tools: [], backend: { complete: async () => ({ text: 'ok' }) } });
    servers.push(server);
    expect(await fs.readFile(path.join(workspace, '.pi', 'deepclause', 'harness.dml'), 'utf8')).toBe(source);
    expect(await fs.readFile(path.join(workspace, '.pi', 'deepclause', 'scripts', 'greet.py'), 'utf8')).toContain('hello');
    // The source serve state is never copied; serve still creates its own state dir.
    await expect(fs.access(path.join(workspace, '.pi', 'deepclause', 'serve', 'state.json'))).rejects.toThrow();
    const sessions = await fetch(`${server.url}/api/sessions`, { headers: { Authorization: `Bearer ${server.token}` } }).then(r => r.json());
    expect(sessions.sessions.length).toBeGreaterThan(0);
    expect((await fetch(`${server.url}/api/workflows`, { headers: { Authorization: `Bearer ${server.token}` } }).then(r => r.json())).entries[0].name).toBe('Greet');
  }, 60000);

  it('never overwrites an existing deployment and refuses an unknown directory', async () => {
    const repository = await deployment();
    const workspace = await directory('dc-clean-ws-');
    await fs.mkdir(path.join(workspace, '.pi', 'deepclause'), { recursive: true });
    await fs.writeFile(path.join(workspace, '.pi', 'deepclause', 'harness.dml'), 'shell(_{kind:agent,system:"Mine",host_tools:[],tools:[],workflows:[]}).');
    const server = await startServe({ workspace, file: '.pi/deepclause/harness.dml', harnessRoot: repository,
      port: 0, model: 'test', provider: 'openai', tools: [], backend: { complete: async () => ({ text: 'ok' }) } });
    servers.push(server);
    expect(await fs.readFile(path.join(workspace, '.pi', 'deepclause', 'harness.dml'), 'utf8')).toContain('Mine');
    const other = await directory('dc-clean-ws-');
    await fs.mkdir(path.join(other, '.pi', 'deepclause'), { recursive: true });
    await fs.writeFile(path.join(other, '.pi', 'deepclause', 'random.txt'), 'x');
    await expect(startServe({ workspace: other, file: '.pi/deepclause/harness.dml', harnessRoot: repository,
      port: 0, model: 'test', provider: 'openai', tools: [], backend: { complete: async () => ({ text: 'ok' }) } }))
      .rejects.toThrow(/non-harness/);
  }, 60000);
});
