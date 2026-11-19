// Work-only client. All harness/model/runtime policy remains on the server.
const $ = selector => document.querySelector(selector);
const el = (tag, text, className) => { const node = document.createElement(tag); if (text !== undefined) node.textContent = text; if (className) node.className = className; return node; };
const button = (text, action) => { const node = el('button', text); node.type = 'button'; node.onclick = () => Promise.resolve(action()).catch(showError); return node; };
const tokenFromUrl = new URLSearchParams(location.hash.slice(1)).get('token');
if (tokenFromUrl) { sessionStorage.setItem('dc-serve-token', tokenFromUrl); history.replaceState(null, '', location.pathname); }
let token = sessionStorage.getItem('dc-serve-token') || '';
let spec;
let sessions = [];
let selected = sessionStorage.getItem('dc-serve-session');
let details = false;
let cursor = 0;
let diagramJob;
let currentImage;
const events = new Map();
const loadedSessions = new Set();
const processSelections = new Map();
const follow = new Map();
const drafts = new Map();
const scrollPositions = new Map();
let restoreScroll = false;
let refreshTimer;
const seen = new Set();
function showError(error) { $('#warning').textContent = String(error.message || error); }
async function api(url, body, method = body === undefined ? 'GET' : 'POST') {
  const response = await fetch('/api/' + url, { method, headers: { Authorization: 'Bearer ' + token, ...(body === undefined ? {} : { 'Content-Type': 'application/json' }) }, body: body === undefined ? undefined : JSON.stringify(body) });
  const result = await response.json();
  if (!response.ok) throw new Error(result.error || response.statusText);
  return result;
}
const current = () => sessions.find(session => session.id === selected);
async function refresh() {
  const result = await api('sessions'); sessions = result.sessions;
  if (!sessions.some(session => session.id === selected)) selected = sessions.find(session => session.state === 'ready')?.id || sessions[0]?.id;
  render();
}
function scheduleRefresh() { if (!refreshTimer) refreshTimer = setTimeout(() => { refreshTimer = undefined; void refresh().catch(showError); }, 150); }
function accept(event, redraw = true) {
  if (redraw) cursor = Math.max(cursor, event.seq);
  if (seen.has(event.seq)) return;
  seen.add(event.seq); if (seen.size > 10000) seen.delete(seen.values().next().value);
  if (event.sessionId) {
    const list = events.get(event.sessionId) || []; list.push(event);
    if (list.length > 3000) list.splice(0, list.length - 3000);
    list.sort((a, b) => a.seq - b.seq);
    events.set(event.sessionId, list);
  }
  if (redraw && event.kind === 'diagram_finished' && event.sessionId === selected && diagramJob?.id === event.operationId) { diagramJob = undefined; void showDiagram(event.payload).catch(showError); }
  if (redraw && event.kind === 'diagram_failed' && event.sessionId === selected && diagramJob?.id === event.operationId) { diagramJob = undefined; showError(event.payload.error); }
  if (redraw && event.sessionId === selected) { renderTranscript(); renderLogs(); }
  if (redraw && !['runtime', 'process_event', 'usage'].includes(event.kind)) scheduleRefresh();
}
async function loadHistory(sessionId, before = 0) {
  let after = before;
  for (;;) {
    const page = await api(`events/history?sessionId=${encodeURIComponent(sessionId)}&after=${after}&limit=1000`);
    for (const event of page.events) accept(event, false);
    if (!page.events.length || page.events.length < 1000) break;
    after = page.events[page.events.length - 1].seq;
  }
}
async function selectSession(id) {
  const message = $('#message');
  if (selected) { drafts.set(selected, message.value); scrollPositions.set(selected, $('#transcript').scrollTop); }
  selected = id; restoreScroll = true; sessionStorage.setItem('dc-serve-session', id); message.value = drafts.get(id) || '';
  if (!loadedSessions.has(id)) { await loadHistory(id); loadedSessions.add(id); }
  await refresh();
}
function render() {
  const session = current();
  $('#sessions').replaceChildren(...sessions.map(item => {
    const liveCount = item.processes.filter(process => !['done', 'crashed', 'killed'].includes(process.state)).length;
    return Object.assign(button(`${item.title}\n${item.operation ? 'Working · ' : ''}${liveCount} processes${item.inputs.length || item.forms.length ? ' · Input needed' : ''} · ${item.state}`, () => selectSession(item.id)), { className: 'session' + (item.id === selected ? ' selected' : '') });
  }));
  $('#session-title').textContent = session?.title || 'Select a session';
  $('#harness').textContent = `${session?.harness || spec?.harness || 'DeepClause'} · Work${session && session.state !== 'ready' ? ' · history' : ''}`;
  const ready = session?.state === 'ready';
  $('#chat').hidden = spec?.shell.kind !== 'agent' || !ready;
  $('#chat button').disabled = !ready || Boolean(session?.operation) || session?.suspended;
  for (const action of document.querySelectorAll('.entry button:last-child')) action.disabled = !ready;
  for (const action of document.querySelectorAll('#workflows .entry button:first-child')) action.disabled = !ready || Boolean(session?.operation) || session?.suspended;
  $('#stop').disabled = !session?.operation;
  $('#resume').hidden = !session?.suspended;
  $('#resume').disabled = !ready || Boolean(session?.operation);
  $('#rename').disabled = !ready; $('#close-session').disabled = !ready && session?.state !== 'interrupted';
  $('#identity').textContent = spec ? `${(session?.hash || spec.hash).slice(0, 12)} · ${session?.provider || spec.provider}/${session?.model || spec.model}${session ? ` · ↑${session.usage.inputTokens} ↓${session.usage.outputTokens}` : ''}` : '';
  renderTranscript(); renderInteractions(); renderProcesses();
}
function renderTranscript() {
  const transcript = $('#transcript'); const atBottom = transcript.scrollTop + transcript.clientHeight >= transcript.scrollHeight - 50;
  const list = events.get(selected) || [];
  const nodes = [];
  let streaming;
  for (const record of list) {
    if (record.kind === 'operation_started') {
      streaming = undefined;
      const op = record.payload;
      nodes.push(el('div', op.kind === 'chat' ? `You: ${op.text}` : op.kind === 'workflow' ? `Run ${op.name}: ${JSON.stringify(op.inputs)}` : 'Resume', 'message'));
    } else if (record.kind === 'runtime') {
      const event = record.payload;
      if (event.type === 'stream') {
        if (!streaming) { streaming = el('div', '', 'message answer'); nodes.push(streaming); }
        streaming.textContent += event.content || ''; continue;
      }
      streaming = undefined;
      if (event.type === 'workflow_result') nodes.push(el('div', `${event.workflow.name}: ${event.workflow.result.status}\n${JSON.stringify(event.workflow.result.outputs, null, 2)}${event.workflow.result.error ? '\n' + event.workflow.result.error : ''}`, 'message ' + (event.workflow.result.ok ? 'answer' : 'error')));
      else if (['answer', 'output', 'error'].includes(event.type)) nodes.push(el('div', event.content || '', 'message ' + event.type));
      else if (details && !['form', 'usage'].includes(event.type)) nodes.push(el('div', `${event.type}: ${event.content || event.toolSummary || event.toolName || event.taskDescription || ''}`, 'message technical'));
    } else if (record.kind === 'diagram_finished') nodes.push(button(`View diagram: ${record.payload.entry}`, () => showDiagram(record.payload)));
    else if (record.kind === 'operation_finished') nodes.push(el('small', `Operation: ${record.payload.status}`));
    else if (record.kind === 'session_interrupted') nodes.push(el('div', record.payload.reason, 'message error'));
  }
  if (!nodes.length) nodes.push(el('div', spec?.shell.welcome || 'Choose a workflow or send a message.', 'message'));
  transcript.replaceChildren(...nodes);
  if (restoreScroll) { transcript.scrollTop = scrollPositions.get(selected) ?? transcript.scrollHeight; restoreScroll = false; }
  else if (atBottom) transcript.scrollTop = transcript.scrollHeight;
}
function fieldControl(field, initial) {
  let input;
  if (field.type === 'null') {
    input = el('input'); input.value = 'null'; input.disabled = true;
  } else if (field.enum) {
    input = el('select'); input.append(el('option', 'Choose…'));
    for (const value of field.enum) { const option = el('option', field.options?.find(option => option.value === value)?.title || value); option.value = value; input.append(option); }
    input.value = initial ?? '';
  } else if (field.type === 'boolean') {
    input = el('input'); input.type = 'checkbox'; input.checked = initial === true;
  } else {
    input = el(field.widget === 'textarea' || field.type === 'array' ? 'textarea' : 'input');
    if (input.tagName === 'INPUT') input.type = ['integer', 'number'].includes(field.type) ? 'number' : field.format === 'date' ? 'date' : 'text';
    if (field.type === 'integer') input.step = '1'; if (field.type === 'number') input.step = 'any';
    if (field.minimum !== undefined) input.min = String(field.minimum); if (field.maximum !== undefined) input.max = String(field.maximum);
    input.value = field.type === 'array' ? JSON.stringify(initial ?? []) : initial ?? '';
    if (field.type === 'file') input.placeholder = 'workspace/relative/path';
  }
  if (field.required && field.type !== 'boolean') input.required = true;
  const label = el('label', undefined, 'field'); label.append(el('span', `${field.title || field.name}${field.required ? ' *' : ''} (${field.type})`), input);
  if (field.description) label.append(el('small', field.description));
  return { node: label, value: () => field.type === 'null' ? null : field.type === 'boolean' ? input.checked : ['integer', 'number'].includes(field.type) ? (input.value === '' ? null : Number(input.value)) : field.type === 'array' ? JSON.parse(input.value) : input.value };
}
const formDrafts = new Map();
function renderInteractions() {
  const root = $('#interactions'); const session = current();
  const signature = JSON.stringify([selected, session?.inputs, session?.forms]);
  if (root.dataset.signature === signature) return;
  root.dataset.signature = signature;
  const nodes = [];
  for (const input of session?.inputs || []) {
    const form = el('form', undefined, 'human-form'); form.append(el('p', input.prompt));
    const answer = input.choices?.length ? el('select') : el('input');
    for (const choice of input.choices || []) answer.append(el('option', choice));
    answer.required = true;
    form.append(answer, el('button', 'Answer'), button('Cancel input', () => api(`sessions/${session.id}/inputs/${input.id}`, {})));
    form.onsubmit = event => { event.preventDefault(); void api(`sessions/${session.id}/inputs/${input.id}`, { answer: answer.value }).then(refresh).catch(showError); };
    nodes.push(form);
  }
  for (const form of session?.forms || []) {
    if (!form.spec) continue;
    const key = `${session.id}:${form.formId}:${form.revision}`;
    const box = el('form', undefined, 'human-form'); box.append(el('h3', form.spec.title || 'Form'));
    if (form.spec.description) box.append(el('p', form.spec.description));
    const state = structuredClone(formDrafts.get(key) || form.values || {});
    const collect = (fields, values, target) => {
      for (const field of fields) {
        if (field.type === 'object') { const group = el('fieldset'); group.append(el('legend', field.title || field.name)); collect(field.properties || [], values[field.name] || {}, group); target.append(group); continue; }
        if (field.widget === 'hidden') continue;
        const control = fieldControl(field, values[field.name] ?? field.default);
        const widget = control.node.querySelector('input,textarea,select');
        const save = () => {
          try { values[field.name] = control.value(); widget.setCustomValidity(''); formDrafts.set(key, state); }
          catch { widget.setCustomValidity('Enter valid JSON for this array.'); }
        };
        control.node.oninput = save; control.node.onchange = save; save(); target.append(control.node);
      }
    };
    // Ensure nested objects are retained for edits.
    const seed = (fields, values) => { for (const field of fields) if (field.type === 'object') { values[field.name] ||= {}; seed(field.properties || [], values[field.name]); } };
    seed(form.spec.fields || [], state); collect(form.spec.fields || [], state, box);
    for (const issue of form.issues || []) box.append(el('p', `${issue.path}: ${issue.message}`, 'error'));
    const actions = form.spec.actions?.length ? form.spec.actions : [{ name: 'submit', title: 'Submit' }, { name: 'cancel', title: 'Cancel' }];
    for (const action of actions) box.append(button(action.title || action.name, async () => {
      if (action.confirm && !confirm(action.confirm)) return;
      if (action.name !== 'cancel' && !box.reportValidity()) return;
      await api(`sessions/${session.id}/forms/${encodeURIComponent(form.formId)}`, { action: action.name, revision: form.revision, values: state });
      await refresh();
    }));
    box.onsubmit = event => event.preventDefault(); nodes.push(box);
  }
  root.replaceChildren(...nodes);
}
function processItems(session) {
  const items = new Map((session?.managedProcesses || []).map(process => [process.id, { ...process, processId: process.id, pid: process.attempt.pid }]));
  for (const process of session?.processes || []) if (process.processId) items.set(process.processId, { ...items.get(process.processId), ...process });
  return [...items.values()];
}
function renderProcesses() {
  const session = current(); const items = processItems(session);
  $('#process-summary').textContent = `${items.filter(item => !['done', 'crashed', 'killed', 'interrupted'].includes(item.state)).length} active`;
  $('#processes').replaceChildren(...items.map(process => {
    const row = el('div', undefined, 'process-row' + (processSelections.get(selected) === process.processId ? ' selected' : ''));
    const name = button(process.name, () => { processSelections.set(selected, process.processId); renderProcesses(); }); name.className = 'name';
    row.append(name, el('span', process.state, 'badge'), el('small', `${(process.registeredAs || []).join(', ')} ${process.currentActivity || ''} q${process.mailboxDepth || 0} · ${process.usage?.totalTokens || 0} tokens`));
    row.append(button('Trace', () => showTrace(process.processId)));
    if (session.state === 'ready' && !['done', 'killed', 'crashed', 'interrupted'].includes(process.state)) row.append(button('Stop', async () => { if (confirm('Stop this process? Linked processes may also stop. A hard-stop fallback interrupts this entire session.')) { await api(`sessions/${session.id}/processes/${process.processId}/stop`, {}); await refresh(); } }));
    return row;
  })); renderLogs();
}
function renderLogs() {
  const processId = processSelections.get(selected); const root = $('#process-inspector');
  if (!processId) { root.replaceChildren(el('small', 'Select a process to inspect its retained and live logs.')); return; }
  const old = root.querySelector('.process-logs'); const scroll = old?.scrollTop || 0;
  const toolbar = el('div', undefined, 'toolbar');
  toolbar.append(el('strong', 'Process output'));
  const followBox = el('input'); followBox.type = 'checkbox'; followBox.checked = follow.get(selected) !== false;
  followBox.onchange = () => follow.set(selected, followBox.checked);
  toolbar.append(followBox, el('span', 'Follow tail'), button('Trace', () => showTrace(processId)));
  const logs = el('div', undefined, 'process-logs');
  const list = (events.get(selected) || []).filter(event => event.processId === processId);
  logs.append(el('small', 'Recent retained events; older output is available through Load saved logs.'));
  for (const record of list) {
    const event = record.payload;
    if (record.kind === 'process_registered') logs.append(el('div', `── Attempt ${record.attemptId} ──`, 'log-line'));
    else if (record.kind === 'process_event' && (details || ['output', 'answer', 'stream', 'exited'].includes(event.type))) logs.append(el('div', event.content || JSON.stringify(event.answer ?? event.reason ?? event.state ?? event), 'log-line'));
  }
  toolbar.append(button('Load saved logs', async () => {
    const sessionId = selected;
    const loadPage = async after => {
      const page = await api(`events/history?sessionId=${encodeURIComponent(sessionId)}&processId=${encodeURIComponent(processId)}&after=${after}&limit=500`);
      const content = el('div');
      content.append(el('p', 'Saved events, oldest first, up to 500 per page.'), el('pre', page.events.map(record => `[${record.time}] ${record.attemptId || ''} ${record.payload.content || JSON.stringify(record.payload)}`).join('\n')));
      if (page.events.length === 500) content.append(button('Next 500 events', () => loadPage(page.events.at(-1).seq)));
      if (after) content.append(button('Back to first page', () => loadPage(0)));
      modal('Saved process logs', content);
    };
    await loadPage(0);
  }));
  root.replaceChildren(toolbar, logs); if (followBox.checked) logs.scrollTop = logs.scrollHeight; else logs.scrollTop = scroll;
}
function modal(title, content) { $('#modal-title').textContent = title; $('#modal-content').replaceChildren(content); if (!$('#modal').open) $('#modal').showModal(); }
async function showTrace(processId) {
  const session = current(); if (!session) return;
  const result = await api(`sessions/${session.id}/${processId ? `processes/${processId}/trace` : 'trace'}`);
  const root = el('div'); root.append(el('p', `Capture: ${result.capture}${result.partial ? ' · partial/live' : ''}${result.truncated ? ' · truncated' : ''}${result.note ? ' · ' + result.note : ''}`));
  const filter = el('input'); filter.placeholder = 'Filter predicate, event or arguments'; root.append(filter);
  const list = el('div', undefined, 'trace-list');
  const draw = () => list.replaceChildren(...result.entries.filter(entry => JSON.stringify(entry).toLowerCase().includes(filter.value.toLowerCase())).map(entry => {
    const node = el('details', undefined, 'trace-entry'); node.style.paddingLeft = `${Math.min(entry.depth || 0, 12) * 12}px`;
    node.append(el('summary', `${entry.type} ${entry.predicate || ''}`), el('pre', `${entry.argsText || JSON.stringify(entry.args || [])}\n${entry.resultText || JSON.stringify(entry.result ?? '')}`)); return node;
  }));
  filter.oninput = draw; draw(); root.append(list); modal(processId ? 'Process execution trace' : 'Session execution trace', root);
}
async function showDiagram(result) {
  if (result.artifactId) result = await api(`diagrams/${encodeURIComponent(result.artifactId)}`);
  if (currentImage) URL.revokeObjectURL(currentImage);
  currentImage = URL.createObjectURL(new Blob([result.svg], { type: 'image/svg+xml' }));
  const root = el('div'); root.append(el('p', 'Model-generated explanation, not an exact execution trace.'));
  const image = el('img', undefined, 'diagram-image'); image.src = currentImage; image.alt = `Diagram of ${result.entry}`;
  root.append(image);
  const source = el('details'); source.append(el('summary', 'Mermaid source'), el('pre', result.mermaid)); root.append(source);
  for (const warning of result.warnings || []) root.append(el('p', warning, 'truncated'));
  modal('Diagram: ' + result.entry, root);
}
async function diagramFor(entry) {
  const sessionId = selected;
  const result = await api(`sessions/${sessionId}/diagrams`, { entry });
  if (result.cached) { await showDiagram(result.diagram); return; }
  diagramJob = { id: result.operationId, sessionId };
  const root = el('div'); root.append(el('p', 'Generating a model-assisted diagram…'), button('Cancel generation', () => api(`sessions/${sessionId}/diagrams/${result.operationId}/cancel`, {})));
  modal('Diagram', root);
}
function workflow(entry) {
  const sessionId = selected; const session = current();
  if (session?.state !== 'ready' || session.operation || session.suspended) { showError('Choose an idle live session first.'); return; }
  const form = el('form', undefined, 'workflow-form');
  const controls = entry.inputs.map(field => fieldControl({ ...field, required: true, widget: field.type === 'string' ? 'textarea' : undefined }));
  for (const control of controls) form.append(control.node);
  form.append(el('button', 'Run workflow'));
  form.onsubmit = event => {
    event.preventDefault(); const inputs = Object.fromEntries(entry.inputs.map((field, index) => [field.name, controls[index].value()]));
    void api(`sessions/${sessionId}/operations`, { kind: 'workflow', name: entry.name, inputs }).then(() => { $('#modal').close(); return refresh(); }).catch(showError);
  };
  modal(entry.name, form);
}
async function boot() {
  if (!token) { token = prompt('Server bearer token (from the serve startup URL):') || ''; sessionStorage.setItem('dc-serve-token', token); }
  spec = await api('harness'); $('#harness').textContent = `${spec.harness} · Work`;
  if (!spec.persistenceAvailable || spec.diagnostics.length) $('#warning').textContent = [...spec.diagnostics, ...(!spec.persistenceAvailable ? ['Event persistence unavailable.'] : [])].join('\n');
  $('#workflows').replaceChildren(...spec.shell.workflows.map(entry => { const node = el('div', undefined, 'entry'); node.append(button(entry.name, () => workflow(entry)), button('Diagram', () => diagramFor(entry.goal))); return node; }));
  $('#tools').replaceChildren(...spec.shell.tools.map(entry => { const node = el('div', undefined, 'entry'); node.append(el('span', `${entry.name}: ${entry.description || ''}`), button('Diagram', () => diagramFor(entry.goal))); return node; }));
  await refresh(); if (selected) await selectSession(selected);
  void feed();
}
async function feed() {
  for (;;) {
    try {
      const response = await fetch(`/api/events?after=${cursor}`, { headers: { Authorization: 'Bearer ' + token } });
      if (!response.ok || !response.body) throw new Error('Event connection refused');
      $('#connection').textContent = 'Connected';
      const reader = response.body.getReader(); const decoder = new TextDecoder(); let pending = '';
      for (;;) {
        const { value, done } = await reader.read(); if (done) break;
        pending += decoder.decode(value, { stream: true });
        let index;
        while ((index = pending.indexOf('\n\n')) !== -1) {
          const frame = pending.slice(0, index); pending = pending.slice(index + 2);
          const data = frame.split('\n').find(line => line.startsWith('data: ')); if (!data) continue;
          if (frame.includes('event: reset')) {
            const head = (await api('sessions')).cursor;
            if (selected) await loadHistory(selected);
            cursor = head; await refresh();
          } else accept(JSON.parse(data.slice(6)));
        }
      }
    } catch (error) { $('#connection').textContent = `Disconnected · reconnecting`; }
    await new Promise(resolve => setTimeout(resolve, 1500));
  }
}
$('#new-session').onclick = () => api('sessions', {}).then(session => { sessions.push(session); return selectSession(session.id); }).catch(showError);
$('#details').onclick = () => { details = !details; $('#details').textContent = details ? 'Hide details' : 'Details'; renderTranscript(); renderLogs(); };
$('#trace').onclick = () => showTrace().catch(showError);
$('#rename').onclick = () => { const title = prompt('Session title', current()?.title); if (title !== null) void api(`sessions/${selected}`, { title }, 'PATCH').then(refresh).catch(showError); };
$('#close-session').onclick = () => { if (confirm('Close this session and stop ALL its processes?')) void api(`sessions/${selected}`, undefined, 'DELETE').then(refresh).catch(showError); };
$('#stop').onclick = () => api(`sessions/${selected}/cancel`, { operationId: current()?.operation?.id }).then(refresh).catch(showError);
$('#resume').onclick = () => api(`sessions/${selected}/operations`, { kind: 'resume' }).then(refresh).catch(showError);
$('#modal-close').onclick = () => $('#modal').close();
$('#chat').onsubmit = event => { event.preventDefault(); const text = $('#message').value; $('#message').value = ''; drafts.delete(selected); void api(`sessions/${selected}/operations`, { kind: 'chat', text }).then(refresh).catch(showError); };
// Periodically refresh badges and persistence warnings even without foreground events.
setInterval(() => { if (spec) { void refresh().catch(() => {}); void api('harness').then(info => { if (!info.persistenceAvailable) showError('Event persistence unavailable; execution continues.'); }).catch(() => {}); } }, 5000);
void boot().catch(showError);
