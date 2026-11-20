const $ = selector => document.querySelector(selector);
const el = (tag, text, className) => { const node = document.createElement(tag); if (text !== undefined) node.textContent = text; if (className) node.className = className; return node; };
const fragment = new URLSearchParams(location.hash.slice(1)).get('token');
if (fragment) { sessionStorage.setItem('dc-serve-token', fragment); history.replaceState(null, '', location.pathname); }
function code(text) {
  const root = el('div', undefined, 'markdown'); const pre = el('pre'); const content = el('code', text); const copy = el('button', 'Copy', 'btn small code-copy'); copy.type = 'button';
  copy.onclick = async () => { try { await navigator.clipboard.writeText(text); copy.textContent = 'Copied'; setTimeout(() => { copy.textContent = 'Copy'; }, 1500); } catch { const range = document.createRange(); range.selectNodeContents(content); getSelection()?.removeAllRanges(); getSelection()?.addRange(range); copy.textContent = 'Selected'; } };
  pre.append(content, copy); root.append(pre); return root;
}
async function load() {
  $('#api-error').hidden = true;
  const token = sessionStorage.getItem('dc-serve-token');
  if (!token) { $('#api-auth').hidden = false; return; }
  try {
    const response = await fetch('/api/docs', { headers: { Authorization: `Bearer ${token}` } });
    if (response.status === 401) { $('#api-auth').hidden = false; throw new Error('Enter the token from the current server startup URL.'); }
    if (!response.ok) throw new Error('Could not load API documentation.');
    const data = await response.json(); $('#api-auth').hidden = true;
    document.title = `${data.deployment.harness} API · DeepClause`;
    $('#api-title').textContent = `${data.deployment.harness} API`;
    $('#api-harness').textContent = data.deployment.harness;
    $('#api-deployment').textContent = `${data.deployment.shellKind} shell · ${data.deployment.provider}/${data.deployment.model} · snapshot ${data.deployment.hash.slice(0, 12)}`;
    const root = $('#api-content'); root.replaceChildren(el('p', data.notice, 'muted'), el('h2', 'Authentication & setup'), code(data.setup));
    const download = el('button', 'Download OpenAPI JSON', 'btn'); download.type = 'button';
    download.onclick = () => { const url = URL.createObjectURL(new Blob([JSON.stringify(data.openapi, null, 2)], { type: 'application/json' })); const a = el('a'); a.href = url; a.download = 'deepclause-openapi.json'; a.click(); setTimeout(() => URL.revokeObjectURL(url), 1000); };
    root.append(download, el('p', 'Commands use shell variables. SESSION_ID, PROCESS_ID, INPUT_ID, FORM_ID and ARTIFACT_ID must be actual values returned by the API. A 202 response means accepted, not succeeded. Watch workflow_result / operation_finished events.', 'muted'));
    const navigation = el('nav', undefined, 'api-toc'); navigation.setAttribute('aria-label', 'API endpoints');
    data.sections.forEach((section, index) => { const link = el('a', section.title); link.href = '#endpoint-' + index; navigation.append(link); }); root.append(navigation);
    data.sections.forEach((section, index) => {
      const article = el('section', undefined, 'api-endpoint'); article.id = 'endpoint-' + index;
      article.append(el('h2', section.title), el('code', `${section.method} ${section.path}`, 'api-route'), el('p', section.description), code(section.curl)); root.append(article);
    });
  } catch (error) { $('#api-error').textContent = String(error.message || error); $('#api-error').hidden = false; }
}
$('#api-auth').onsubmit = event => { event.preventDefault(); sessionStorage.setItem('dc-serve-token', $('#api-token').value.trim()); $('#api-token').value = ''; void load(); };
void load();
