// Keep newly factored UI helpers inline in app.js so an already-running server
// with an older static route whitelist can still serve the rebuilt client.
import * as fs from 'node:fs/promises';
const app=await fs.readFile('src/serve/ui/app.js','utf8');
const marker="import {createAuthoringPanel,versionFilesSection} from '/authoring.js';";
if(!app.includes(marker))throw new Error('Authoring UI entry import changed');
const diff=(await fs.readFile('src/serve/ui/diff.js','utf8')).replace('export function lineDiff','function lineDiff');
const author=(await fs.readFile('src/serve/ui/authoring.js','utf8')).replace("import {lineDiff} from '/diff.js';",'').replace('export function createAuthoringPanel','function createAuthoringPanel').replace('export function versionFilesSection','function versionFilesSection');
await fs.writeFile('dist/serve/ui/app.js',app.replace(marker,diff+'\n'+author));
