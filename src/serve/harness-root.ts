import * as fs from 'node:fs/promises';
import * as path from 'node:path';

const SKIP = new Set(['serve', 'repl', 'artifacts', 'uploads', 'tests', '__pycache__', '.git', 'node_modules', '.deepclause', 'agent.dml']);
const MAX_FILES = 512;
const MAX_BYTES = 32 * 1024 * 1024;

async function exists(target: string): Promise<boolean> {
  return fs.lstat(target).then(() => true, () => false);
}

async function copyTree(source: string, destination: string, budget: { files: number; bytes: number }): Promise<void> {
  const entries = await fs.readdir(source, { withFileTypes: true });
  for (const entry of entries) {
    if (SKIP.has(entry.name) || entry.name.endsWith('.pyc')) continue;
    if (entry.isSymbolicLink()) throw new Error(`Harness root must not contain symlinks: ${entry.name}`);
    const from = path.join(source, entry.name), to = path.join(destination, entry.name);
    if (entry.isDirectory()) {
      await fs.mkdir(to, { recursive: true, mode: 0o700 });
      await copyTree(from, to, budget);
      continue;
    }
    if (!entry.isFile()) continue;
    const stat = await fs.stat(from);
    budget.files += 1; budget.bytes += stat.size;
    if (budget.files > MAX_FILES || budget.bytes > MAX_BYTES) throw new Error('Harness root exceeds the provisioning limits');
    await fs.writeFile(to, await fs.readFile(from), { mode: 0o600, flag: 'wx' });
  }
}

/**
 * Provision a clean workspace from an external harness deployment.
 *
 * `--harness-root` names a directory containing `harness.dml` (the deployment
 * directory, usually `<repo>/.pi/deepclause`). The harness file and its linked
 * assets must live under `<workspace>/.pi/deepclause/`, because DML script paths,
 * published assets and serve state are workspace-relative. This copies the
 * runtime tree once, never overwrites an existing deployment, and refuses to
 * write into a non-empty unknown directory.
 */
export async function provisionHarnessRoot(root: string, workspace: string): Promise<{ source: string; destination: string; provisioned: boolean }> {
  const resolved = await fs.realpath(path.resolve(root));
  // Accept either the deployment directory or the repository root that holds it.
  const source = await exists(path.join(resolved, 'harness.dml'))
    ? resolved
    : await exists(path.join(resolved, '.pi', 'deepclause', 'harness.dml'))
      ? path.join(resolved, '.pi', 'deepclause')
      : resolved;
  if (!(await exists(path.join(source, 'harness.dml')))) throw new Error('Harness root must contain harness.dml (or .pi/deepclause/harness.dml)');
  const destination = path.join(workspace, '.pi', 'deepclause');
  if (source === destination) return { source, destination, provisioned: false };
  const present = await exists(destination);
  if (present) {
    const entries = await fs.readdir(destination).catch(() => []);
    if (entries.length === 0) { /* empty: provision below */ }
    else if (await exists(path.join(destination, 'harness.dml'))) return { source, destination, provisioned: false };
    else throw new Error(`Workspace already has a non-harness ${path.relative(workspace, destination)} directory; refusing to overwrite it`);
  }
  await fs.mkdir(destination, { recursive: true, mode: 0o700 });
  await copyTree(source, destination, { files: 0, bytes: 0 });
  return { source, destination, provisioned: true };
}
