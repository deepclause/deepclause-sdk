import { describe, expect, it } from 'vitest';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
const cli = fileURLToPath(new URL('../dist/cli/index.js', import.meta.url));
describe('CLI sandbox network permission', () => {
  it.each(['run','repl','serve'])('%s advertises explicit network enable/disable switches', command => {
    const result = spawnSync(process.execPath,[cli,command,'--help'],{encoding:'utf8',timeout:15000});
    expect(result.status,result.stderr).toBe(0);
    expect(result.stdout).toContain('--allow-network'); expect(result.stdout).toContain('--no-allow-network');
  });
  it.each([['run','missing.dml'],['repl'],['serve','missing.dml']])('rejects a VM-only permission without a VM: %j', (...command) => {
    const result = spawnSync(process.execPath,[cli,...command,'--allow-network'],{encoding:'utf8',timeout:15000});
    expect(result.status).toBe(1); expect(result.stderr).toContain('--allow-network requires --sandbox');
  });
});
