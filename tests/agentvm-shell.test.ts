import { mkdtemp, rm } from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import { describe, expect, it } from 'vitest';
import { quoteArgv } from '../src/repl/toolset.js';
import { AgentVMManager } from '../src/system/runtime/agentvm-manager.js';

// Opt in: boots a real VM, uses no model/network, and only mounts a temporary
// workspace. Keep separate from agentvm-manager.test.ts's mocked ownership tests.
describe.skipIf(process.env.DC_TEST_AGENTVM !== '1')('AgentVM programmatic shell output', () => {
  it('round-trips multiline argv as JSON, preserves real > output, and initializes replacement VMs', async () => {
    const root = await mkdtemp(path.join(os.tmpdir(), 'dc-agentvm-json-'));
    const shell = new AgentVMManager(root, false, 30000);
    const value = "Heading 'quoted' $HOME; literal\n> actual data\nsecond line\n🙂";
    const command = quoteArgv(['python3', '-c',
      'import json,sys; print(json.dumps({"value":sys.argv[1]}))', value]);
    try {
      const result = await shell.exec(command);
      expect(result.exitCode).toBe(0);
      expect(JSON.parse(result.stdout)).toEqual({ value });
      // Fix shell prompts at initialization, not by stripping output that might
      // be the program's genuine data.
      expect((await shell.exec("printf '%s' '> > legitimate data'")).stdout).toBe('> > legitimate data');
      await shell.dispose();
      const replacement = await shell.exec(command);
      expect(replacement.exitCode).toBe(0);
      expect(JSON.parse(replacement.stdout)).toEqual({ value });
    } finally {
      await shell.dispose();
      await rm(root, { recursive: true, force: true });
    }
  }, 90000);
});
