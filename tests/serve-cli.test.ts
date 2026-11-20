import { describe, expect, it } from 'vitest';
import { spawn } from 'node:child_process';
import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import * as os from 'node:os';
import { fileURLToPath } from 'node:url';

const cli = fileURLToPath(new URL('../dist/cli/index.js', import.meta.url));
describe('deepclause serve CLI', () => {
  it.each([
    { label: 'default bash', flags: [], tools: ['bash'], model: 'gpt-4o', provider: 'openai' },
    { label: 'explicit bash', flags: ['--tools', 'bash'], tools: ['bash'], model: 'gpt-4o', provider: 'openai' },
    { label: 'AgentVM sandbox', flags: ['--sandbox', '--require-sandbox'], tools: ['bash'], model: 'gpt-4o', provider: 'openai' },
    { label: 'disabled tools and selected model', flags: ['--no-tools', '--model', 'anthropic:claude-sonnet-4-20250514'], tools: [], model: 'claude-sonnet-4-20250514', provider: 'anthropic' },
  ])('starts with $label without legacy initialization or credentials, and shuts down cleanly', async ({ flags, tools, model, provider }) => {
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
      expect(info.model).toBe(model); expect(info.provider).toBe(provider); expect(stdout).toContain(`Model: ${provider}/${model}`);
      expect(stdout).toMatch(/Listening: 127\.0\.0\.1:\d+/);
      expect(stdout).toContain(`Shell backend: ${info.capabilities.executionBackend}`);
      if (flags.includes('--sandbox')) {
        expect(info.capabilities).toMatchObject({ sandbox: true, executionBackend: 'agentvm' });
        expect(stdout).toContain('Shell backend: agentvm (sandboxed)');
      }
      await expect(fs.stat(path.join(workspace, '.deepclause'))).rejects.toThrow();
      child.kill('SIGTERM'); expect(await exited).toBe(0);
      await expect(fs.stat(path.join(workspace, '.pi/deepclause/serve/server.lock'))).rejects.toThrow();
    } finally { if (child.exitCode === null) child.kill('SIGKILL'); await exited; await fs.rm(workspace, { recursive: true, force: true }); }
  }, 40000);

  it.each([
    { label: 'pi main (bare flag)', name: 'main', flags: ['--harness'], store: '.pi/deepclause/repl', expected: 'main' },
    { label: 'pi saved', name: 'saved', flags: ['--harness', 'saved'], store: '.pi/deepclause/repl', expected: 'saved' },
    { label: 'SDK main (bare flag)', name: 'main', flags: ['--harness'], store: '.deepclause/repl', expected: 'main' },
    { label: 'SDK main (named flag)', name: 'main', flags: ['--harness', 'main'], store: '.deepclause/repl', expected: 'main' },
    { label: 'SDK main (explicit file)', name: 'main', flags: ['.deepclause/repl/harnesses/main/harness.dml'], store: '.deepclause/repl', expected: 'harness' },
  ])('loads $label read-only', async ({ name, flags, store, expected }) => {
    const workspace = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-serve-cli-slot-'));
    const slot = path.join(workspace, store, 'harnesses', name); await fs.mkdir(slot, { recursive: true });
    await fs.writeFile(path.join(slot, 'harness.dml'), 'hello("world"). shell(_{kind:workflow,system:"",welcome:"Hello",host_tools:[],tools:[],workflows:[_{name:"Hello",goal:"hello",inputs:[],outputs:[_{name:"Result",type:string}]}]}).');
    const child = spawn(process.execPath, [cli, 'serve', ...flags, '--backend', 'env', '--port', '0'], { cwd: workspace, stdio: ['ignore', 'pipe', 'pipe'] });
    let output = ''; let error = ''; child.stdout.on('data', chunk => { output += chunk; }); child.stderr.on('data', chunk => { error += chunk; });
    const exited = new Promise(resolve => child.once('exit', resolve));
    try {
      const end = Date.now() + 30000; while (!output.includes('#token=') && Date.now() < end && child.exitCode === null) await new Promise(resolve => setTimeout(resolve, 50));
      expect(output, error).toContain('#token=');
      const url = new URL(/http:\/\/[^\s]+/.exec(output)![0]); const token = new URLSearchParams(url.hash.slice(1)).get('token');
      const info = await fetch(url.origin + '/api/harness', { headers: { Authorization: `Bearer ${token}` } }).then(response => response.json()) as any;
      expect(info.harness).toBe(expected);
      expect(await fs.readdir(slot)).toEqual(['harness.dml']); // Loading never initializes/modifies the shared slot.
      child.kill('SIGTERM'); expect(await exited).toBe(0);
    } finally { if (child.exitCode === null) child.kill('SIGKILL'); await exited; await fs.rm(workspace, { recursive: true, force: true }); }
  }, 40000);
});
