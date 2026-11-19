// Self-contained browser ESM; no frontend build server or runtime CDN.
import { createRequire } from 'node:module';
import { copyFile, mkdir } from 'node:fs/promises';
import { dirname, join } from 'node:path';
const require = createRequire(import.meta.url);
const destination = new URL('../dist/serve/ui/', import.meta.url);
await mkdir(destination, { recursive: true });
for (const [name, file, output] of [['marked', 'marked.esm.js', 'marked.js'], ['dompurify', 'purify.es.mjs', 'purify.js']]) {
  const directory = dirname(require.resolve(name));
  await copyFile(join(directory, file), new URL(output, destination));
  await copyFile(join(directory, '..', 'LICENSE'), new URL(`${name}-LICENSE.txt`, destination));
}
