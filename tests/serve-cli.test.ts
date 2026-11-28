import { describe, expect, it } from 'vitest';
import { spawn } from 'node:child_process';
import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import * as os from 'node:os';
import * as http from 'node:http';
import { fileURLToPath } from 'node:url';

const cli = fileURLToPath(new URL('../dist/cli/index.js', import.meta.url));
describe('deepclause serve CLI', () => {
  it.each([
    { label: 'default bash', flags: [], tools: ['bash'], model: 'gpt-4o', provider: 'openai' },
    { label: 'explicit bash', flags: ['--tools', 'bash'], tools: ['bash'], model: 'gpt-4o', provider: 'openai' },
    { label: 'Host check disabled', flags: ['--no-host-check'], tools: ['bash'], model: 'gpt-4o', provider: 'openai' },
    { label: 'Origin check disabled', flags: ['--no-origin-check'], tools: ['bash'], model: 'gpt-4o', provider: 'openai' },
    { label: 'both request checks disabled', flags: ['--no-host-check', '--no-origin-check'], tools: ['bash'], model: 'gpt-4o', provider: 'openai' },
    { label: 'non-loopback without public-url and both checks disabled', flags: ['--host', '0.0.0.0', '--no-host-check', '--no-origin-check', '--token-env', 'DC_SERVE_TEST_TOKEN'], tools: ['bash'], model: 'gpt-4o', provider: 'openai' },
    { label: 'AgentVM sandbox', flags: ['--sandbox', '--require-sandbox'], tools: ['bash'], model: 'gpt-4o', provider: 'openai' },
    { label: 'AgentVM with networking', flags: ['--sandbox', '--allow-network'], tools: ['bash'], model: 'gpt-4o', provider: 'openai' },
    { label: 'AgentVM networking explicitly disabled', flags: ['--sandbox', '--allow-network', '--no-allow-network'], tools: ['bash'], model: 'gpt-4o', provider: 'openai' },
    { label: 'opt-in local previews', flags: ['--sandbox', '--allow-network', '--allow-previews'], tools: ['bash'], model: 'gpt-4o', provider: 'openai' },
    { label: 'disabled tools and selected model', flags: ['--no-tools', '--model', 'anthropic:claude-sonnet-4-20250514'], tools: [], model: 'claude-sonnet-4-20250514', provider: 'anthropic' },
  ])('starts with $label without legacy initialization or credentials, and shuts down cleanly', async ({ flags, tools, model, provider }) => {
    const workspace = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-serve-cli-'));
    await fs.writeFile(path.join(workspace, 'hello.dml'), 'hello("world"). shell(_{kind:workflow,system:"",welcome:"Hello",host_tools:[],tools:[],workflows:[_{name:"Hello",goal:"hello",inputs:[],outputs:[_{name:"Result",type:string}]}]}).');
    const child = spawn(process.execPath, [cli, 'serve', 'hello.dml', '--backend', 'env', '--host', '127.0.0.1', '--port', '0', ...flags], { cwd: workspace, env: { ...process.env, DC_SERVE_TEST_TOKEN: 'request-checks-test-token-at-least-24-characters' }, stdio: ['ignore', 'pipe', 'pipe'] });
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
      expect(info.capabilities.network).toBe(flags.includes('--allow-network') && !flags.includes('--no-allow-network'));
      expect(info.capabilities.appPreviews).toBe(flags.includes('--allow-previews'));
      expect(info.model).toBe(model); expect(info.provider).toBe(provider); expect(stdout).toContain(`Model: ${provider}/${model}`);
      const bindHost = flags.includes('0.0.0.0') ? '0.0.0.0' : '127.0.0.1';
      expect(stdout).toContain(`Listening: ${bindHost}:${url.port}`);
      const status = (extra: Record<string, string>) => new Promise<number | undefined>((resolve, reject) => {
        http.get(url.origin + '/api/harness', { headers: { ...headers, ...extra } }, response => { response.resume(); resolve(response.statusCode); }).on('error', reject);
      });
      const hostCheck = !flags.includes('--no-host-check'), originCheck = !flags.includes('--no-origin-check');
      expect(await status({ Host: 'alias.example.test' })).toBe(hostCheck ? 403 : 200);
      expect(await status({ Origin: 'https://foreign.example' })).toBe(originCheck ? 403 : 200);
      expect(await status({ authorization: '' })).toBe(401);
      expect(stdout).toContain(`HTTP request checks: Host ${hostCheck ? 'enabled' : 'disabled'} · Origin ${originCheck ? 'enabled' : 'disabled'}.`);
      if (!hostCheck || !originCheck) expect(stderr).toContain('Bearer authentication remains required; CORS is not enabled');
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
    ['--allow-network'], ['--allow-previews'], ['--sandbox', '--allow-previews'],
    ['--sandbox', '--allow-network', '--allow-previews', '--no-tools'],
    ['--sandbox', '--allow-network', '--allow-previews', '--host', '0.0.0.0'],
  ])('rejects invalid sandbox/preview permissions %j', async (...flags) => {
    const workspace = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-preview-cli-invalid-'));
    const child = spawn(process.execPath, [cli, 'serve', 'missing.dml', '--backend', 'env', ...flags], {cwd:workspace,stdio:['ignore','pipe','pipe']});
    let error = ''; child.stderr.on('data', chunk => {error += chunk;});
    try {
      expect(await new Promise(resolve=>child.once('exit',resolve))).toBe(1);
      expect(error).toMatch(/requires|require|Non-loopback/);
      await expect(fs.stat(path.join(workspace,'.pi/deepclause/serve/server.lock'))).rejects.toThrow();
    } finally { await fs.rm(workspace,{recursive:true,force:true}); }
  });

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
