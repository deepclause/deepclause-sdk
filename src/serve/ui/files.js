import { icon } from '/icons.js';
let download = async () => { throw new Error('Downloads are not connected'); };
export function configureDownloads(action) { download = action; }
export function fileRibbon(file, label) {
  const link = document.createElement('a'); link.className = 'file-ribbon';
  link.href = '/api/files/content?path=' + encodeURIComponent(file.path); link.download = file.name || file.path.split('/').at(-1) || 'download';
  const copy = document.createElement('span');
  const title = document.createElement('strong'); title.textContent = label || file.name || link.download;
  const detail = document.createElement('small'); detail.textContent = file.path + (Number.isFinite(file.size) ? ` · ${file.size.toLocaleString()} bytes` : '');
  copy.append(title, detail); link.append(icon('file'),copy,icon('download')); link.title = 'Download ' + file.path;
  link.onclick = event => { event.preventDefault(); void download(file); };
  return link;
}
