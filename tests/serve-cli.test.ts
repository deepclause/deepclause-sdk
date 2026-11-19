import { describe, expect, it } from 'vitest';
import { spawn } from 'node:child_process';
import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import * as os from 'node:os';
import { fileURLToPath } from 'node:url';

const cli = fileURLToPath(new URL('../dist/cli/index.js', import.meta.url));
describe('deepclause serve CLI', () => {
  it.each([
    { label: 'default bash', flags: [], tools: ['bash'] },
    { label: 'explicit bash', flags: ['--tools', 'bash'], tools: ['bash'] },
    { label: 'disabled tools', flags: ['--no-tools'], tools: [] },
  ])('starts with $label without legacy initialization or credentials, and shuts down cleanly', async ({ flags, tools }) => {
    const workspace = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-serve-cli-'));
    await fs.writeFile(path.join(workspace, 'hello.dml'), 'hello("world"). shell(_{kind:workflow,system:"",welcome:"Hello",host_tools:[],tools:[],workflows:[_{name:"Hello",goal:"hello",inputs:[],outputs:[_{name:"Result",type:string}]}]}).');
    const child = spawn(process.execPath, [cli, 'serve', 'hello.dml', '--backend', 'env', '--host', '127.0.0.1', '--port', '0', ...flags], { cwd: workspace, stdio: ['ignore', 'pipe', 'pipe'] });
    let stdout = ''; let stderr = '';
    child.stdout.on('data', chunk => { stdout += chunk; }); child.stderr.on('data', chunk => { stderr += chunk; });
    const exited = new Promise<number | null>(resolve => child.once('exit', resolve));
    try {
      const until = Date.now() + 30000;
      while (!stdout.includes('#token=') && Date.now() < until && child.exitCode === null) await new Promise(resolve => setTimeout(resolve, 50));
      expect(stdout, stderr).toContain('#token=');
      const address = /http:\/\/[^\s]+/.exec(stdout)![0]; const url = new URL(address); const token = new URLSearchParams(url.hash.slice(1)).get('token');
      const headers = { authorization: `Bearer ${token}` };
      const info = await fetch(url.origin + '/api/harness', { headers }).then(response => response.json()) as any;
      expect(info.shell.kind).toBe('workflow'); expect(info.capabilities.tools).toEqual(tools);
      expect(stdout).toMatch(/Listening: 127\.0\.0\.1:\d+/);
      await expect(fs.stat(path.join(workspace, '.deepclause'))).rejects.toThrow();
      child.kill('SIGTERM'); expect(await exited).toBe(0);
      await expect(fs.stat(path.join(workspace, '.pi/deepclause/serve/server.lock'))).rejects.toThrow();
    } finally { if (child.exitCode === null) child.kill('SIGKILL'); await exited; await fs.rm(workspace, { recursive: true, force: true }); }
  }, 40000);
});
