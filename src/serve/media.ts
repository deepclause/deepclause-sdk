import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import { randomBytes } from 'node:crypto';
import type { IncomingMessage, ServerResponse } from 'node:http';
import { FileError, WorkspaceFiles } from './files.js';

/**
 * Short-lived, path-bound grants for inline media and HTML mini-apps.
 *
 * The Work bearer token is never placed in an `<img src>` or an iframe URL: a
 * random token is issued per file (or per HTML directory) and expires. Tokens
 * cannot be replayed against another path, cannot escape the granted file or
 * directory, and are revoked when their session disappears.
 */
export interface FileGrant {
  kind: 'file';
  sessionId: string;
  file: string;
  name: string;
  mimeType: string;
  size: number;
  expires: number;
}
export interface HtmlGrant {
  kind: 'html';
  sessionId: string;
  root: string;
  entry: string;
  expires: number;
}
export type MediaGrant = FileGrant | HtmlGrant;

const IMAGE_TYPES: Record<string, string> = {
  '.png': 'image/png', '.jpg': 'image/jpeg', '.jpeg': 'image/jpeg', '.gif': 'image/gif',
  '.webp': 'image/webp', '.svg': 'image/svg+xml', '.avif': 'image/avif',
};
const VIDEO_TYPES: Record<string, string> = {
  '.mp4': 'video/mp4', '.webm': 'video/webm', '.mov': 'video/quicktime', '.m4v': 'video/mp4',
};
export const IMAGE_LIMIT = 16 * 1024 * 1024;
export const VIDEO_LIMIT = 64 * 1024 * 1024;
const HTML_FILE_LIMIT = 8 * 1024 * 1024;
const HTML_ASSET_LIMIT = 8 * 1024 * 1024;

/** Extension MIME for a renderable media file (images or video), if any. */
export function mediaMime(relative: string): string | undefined {
  const extension = path.extname(relative).toLowerCase();
  return IMAGE_TYPES[extension] ?? VIDEO_TYPES[extension];
}
export function isVideoMime(mime: string): boolean { return mime.startsWith('video/'); }

export class MediaGrants {
  private grants = new Map<string, MediaGrant>();
  constructor(private readonly ttlMs = 10 * 60 * 1000, private readonly htmlTtlMs = 60 * 60 * 1000) {}

  async issueFile(files: WorkspaceFiles, sessionId: string, value: unknown, now = Date.now()): Promise<{ token: string; grant: FileGrant }> {
    const info = await files.info(value);
    const mimeType = mediaMime(info.path);
    if (!mimeType) throw new FileError(415, 'Only image and video files render inline; use download_file for other files');
    const limit = isVideoMime(mimeType) ? VIDEO_LIMIT : IMAGE_LIMIT;
    if (info.size > limit) throw new FileError(413, `Media exceeds ${Math.round(limit / 1024 / 1024)} MiB`);
    const { target } = await files.resolve(info.path);
    const token = randomBytes(24).toString('base64url');
    const grant: FileGrant = { kind: 'file', sessionId, file: target, name: info.name, mimeType, size: info.size, expires: now + this.ttlMs };
    this.grants.set(token, grant);
    return { token, grant };
  }

  async issueHtml(files: WorkspaceFiles, sessionId: string, value: unknown, now = Date.now()): Promise<{ token: string; grant: HtmlGrant }> {
    const info = await files.info(value);
    if (!/\.html?$/i.test(info.path)) throw new FileError(415, 'Expected an .html or .htm file');
    if (info.size > HTML_FILE_LIMIT) throw new FileError(413, 'HTML file exceeds 8 MiB');
    const { target } = await files.resolve(info.path);
    const root = path.dirname(target);
    const token = randomBytes(24).toString('base64url');
    const grant: HtmlGrant = { kind: 'html', sessionId, root, entry: path.basename(target), expires: now + this.htmlTtlMs };
    this.grants.set(token, grant);
    return { token, grant };
  }

  resolve(token: string, now = Date.now()): MediaGrant | undefined {
    const grant = this.grants.get(token);
    if (!grant) return undefined;
    if (grant.expires <= now) { this.grants.delete(token); return undefined; }
    return grant;
  }

  /** Drop expired grants opportunistically (called when issuing). */
  prune(now = Date.now()): void {
    for (const [token, grant] of this.grants) if (grant.expires <= now) this.grants.delete(token);
  }

  revokeSession(sessionId: string): void {
    for (const [token, grant] of this.grants) if (grant.sessionId === sessionId) this.grants.delete(token);
  }
}

/** Resolve a path inside an HTML grant's directory, refusing escapes and symlinks. */
export async function resolveHtmlAsset(grant: HtmlGrant, requested: string): Promise<string | undefined> {
  let decoded: string;
  try { decoded = decodeURIComponent(requested); } catch { return undefined; }
  if (!decoded || decoded.includes('\x00') || decoded.split('/').some(part => part === '..' || part === '')) {
    if (decoded !== '' && decoded !== '/') return undefined;
    decoded = grant.entry;
  }
  const candidate = path.resolve(grant.root, decoded.replace(/^\/+/, ''));
  const relative = path.relative(grant.root, candidate);
  if (relative.startsWith('..') || path.isAbsolute(relative)) return undefined;
  // Refuse symlinks on every component (a workspace dir may be swapped).
  let current = grant.root;
  for (const part of relative.split(path.sep).filter(Boolean)) {
    current = path.join(current, part);
    const stat = await fs.lstat(current).catch(() => undefined);
    if (!stat || stat.isSymbolicLink() || !stat.isFile()) return undefined;
  }
  return candidate;
}

export function mediaHeaders(mimeType: string, frameAncestors: string, selfOrigin = frameAncestors): Record<string, string> {
  const html = mimeType.startsWith('text/html') || mimeType === 'image/svg+xml';
  // The iframe is sandboxed (opaque origin), where CSP 'self' does not match.
  // Name the serving origin explicitly so relative CSS/JS/images load.
  const scope = selfOrigin === "'none'" ? "'self'" : selfOrigin;
  return {
    'content-type': mimeType,
    'cache-control': 'no-store',
    'referrer-policy': 'no-referrer',
    'x-content-type-options': 'nosniff',
    'content-security-policy': html
      ? `sandbox allow-scripts; default-src ${scope} data: blob:; script-src ${scope} 'unsafe-inline' 'unsafe-eval'; style-src ${scope} 'unsafe-inline'; img-src ${scope} data: blob:; media-src ${scope} data: blob:; connect-src ${scope}; frame-src 'none'; object-src 'none'; base-uri ${scope}; form-action 'none'; frame-ancestors ${frameAncestors}`
      : `default-src 'none'; img-src ${scope} data:; media-src ${scope}; frame-ancestors ${frameAncestors}`,
  };
}

/** Stream one file with Range support (video seeking), bounded to `limit` bytes. */
export async function streamFile(request: IncomingMessage, response: ServerResponse, file: string, limit: number, headers: Record<string, string>): Promise<void> {
  const stat = await fs.stat(file);
  if (!stat.isFile()) throw new FileError(404, 'Not found');
  if (stat.size > limit) throw new FileError(413, 'Media exceeds its size limit');
  const range = request.headers.range;
  if (range) {
    const match = /^bytes=(\d*)-(\d*)$/.exec(range);
    if (!match) { response.writeHead(416, { 'content-range': `bytes */${stat.size}` }); response.end(); return; }
    const start = match[1] === '' ? Math.max(0, stat.size - Number(match[2])) : Number(match[1]);
    const end = match[1] === '' || match[2] === '' ? stat.size - 1 : Math.min(Number(match[2]), stat.size - 1);
    if (!Number.isSafeInteger(start) || !Number.isSafeInteger(end) || start > end || start >= stat.size) {
      response.writeHead(416, { 'content-range': `bytes */${stat.size}` }); response.end(); return;
    }
    response.writeHead(206, { ...headers, 'content-range': `bytes ${start}-${end}/${stat.size}`, 'accept-ranges': 'bytes', 'content-length': String(end - start + 1) });
    const handle = await fs.open(file, 'r');
    try { await handle.createReadStream({ start, end }).pipe(response); } finally { /* stream closes the handle */ }
    return;
  }
  response.writeHead(200, { ...headers, 'accept-ranges': 'bytes', 'content-length': String(stat.size) });
  const handle = await fs.open(file, 'r');
  await handle.createReadStream().pipe(response);
}

/** MIME for files served inside an HTML mini-app directory. */
export function htmlAssetMime(relative: string): string | undefined {
  const extension = path.extname(relative).toLowerCase();
  return ({
    '.html': 'text/html; charset=utf-8', '.htm': 'text/html; charset=utf-8',
    '.css': 'text/css; charset=utf-8', '.js': 'text/javascript; charset=utf-8', '.mjs': 'text/javascript; charset=utf-8',
    '.json': 'application/json; charset=utf-8', '.txt': 'text/plain; charset=utf-8',
    '.svg': 'image/svg+xml', '.png': 'image/png', '.jpg': 'image/jpeg', '.jpeg': 'image/jpeg',
    '.gif': 'image/gif', '.webp': 'image/webp', '.avif': 'image/avif',
    '.mp4': 'video/mp4', '.webm': 'video/webm', '.mp3': 'audio/mpeg', '.wav': 'audio/wav',
    '.woff': 'font/woff', '.woff2': 'font/woff2', '.wasm': 'application/wasm',
  } as Record<string, string>)[extension];
}

export { HTML_FILE_LIMIT, HTML_ASSET_LIMIT };
