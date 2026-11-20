// Work-only client. Runtime policy stays on the server; no executable HTML bridge.
import { icon, decorate } from '/icons.js';
import { markdown } from '/markdown.js';
const $ = selector => document.querySelector(selector);
const el = (tag, text, className) => { const node = document.createElement(tag); if (text !== undefined) node.textContent = text; if (className) node.className = className; return node; };
const button = (text, action, glyph, className = 'btn') => {
  const node = el('button', undefined, className); node.type = 'button';
  if (glyph) node.append(icon(glyph)); if (text) node.append(document.createTextNode(text));
  node.onclick = () => Promise.resolve().then(action).catch(showError); return node;
};
decorate();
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
let sending = false;
let sessionKey = '';
let transcriptKey = '';
let processKey = '';
let frame;
let dockOpen = innerWidth > 960 && localStorage.getItem('dc-serve-dock') === 'true';
const announcedProcesses = new Set();
function showError(error) {
  const text = String(error?.message || error);
  $('#warning').textContent = text; $('#warning-bar').hidden = false;
  if ($('#modal').open) { $('#modal-error').textContent = text; $('#modal-error').hidden = false; }
}
function toggleNav(open = !$('#layout').classList.contains('nav-open')) {
  $('#layout').classList.toggle('nav-open', open); $('#sidebar-toggle').setAttribute('aria-expanded', String(open));
  if (open && innerWidth <= 960) toggleDock(false);
  syncPanels();
}
function toggleDock(open = !dockOpen) {
  dockOpen = open; localStorage.setItem('dc-serve-dock', String(open));
  $('#layout').classList.toggle('dock-open', open); $('#process-toggle').setAttribute('aria-expanded', String(open));
  if (open && innerWidth <= 960) { $('#layout').classList.remove('nav-open'); $('#sidebar-toggle').setAttribute('aria-expanded', 'false'); }
  syncPanels();
}
function syncPanels() {
  const mobile = innerWidth <= 960; const nav = $('#layout').classList.contains('nav-open');
  $('#sidebar').inert = mobile && !nav; $('#process-section').inert = !dockOpen;
  $('#layout > main').inert = mobile && (nav || dockOpen);
  $('#pane-backdrop').hidden = !(mobile && (nav || dockOpen));
}
function scheduleDraw() {
  if (frame) return;
  frame = requestAnimationFrame(() => { frame = undefined; renderTranscript(); renderLogs(); });
}
async function api(url, body, method = body === undefined ? 'GET' : 'POST') {
  const response = await fetch('/api/' + url, { method, headers: { Authorization: 'Bearer ' + token, ...(body === undefined ? {} : { 'Content-Type': 'application/json' }) }, body: body === undefined ? undefined : JSON.stringify(body) });
  const result = await response.json();
  if (!response.ok) throw Object.assign(new Error(result.error || response.statusText), { status: response.status });
  return result;
}
const current = () => sessions.find(session => session.id === selected);
const canReopen = session => session?.kind === 'agent' && ['closed', 'interrupted'].includes(session.state) && session.hash === spec?.hash && spec?.shell.kind === 'agent';
const canMessage = session => session?.kind === 'agent' && (session.state === 'ready' || canReopen(session));
async function refresh() {
  const result = await api('sessions'); sessions = result.sessions;
  if (!sessions.some(session => session.id === selected)) selected = sessions.find(session => session.kind === 'agent' && session.state === 'ready')?.id || sessions.at(-1)?.id;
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
  if (redraw && event.kind === 'diagram_finished' && diagramJob?.id === event.operationId) { diagramJob = undefined; void showDiagram(event.payload).catch(showError); }
  if (redraw && event.kind === 'diagram_failed' && diagramJob?.id === event.operationId) { diagramJob = undefined; showError(event.payload.error); }
  if (redraw && event.sessionId === selected) scheduleDraw();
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
  selected = id; restoreScroll = true; transcriptKey = ''; processKey = ''; toggleNav(false);
  sessionStorage.setItem('dc-serve-session', id); message.value = drafts.get(id) || '';
  if (!loadedSessions.has(id)) { await loadHistory(id); loadedSessions.add(id); }
  await refresh();
}
const terminal = state => ['done', 'crashed', 'killed', 'interrupted'].includes(state);
function sessionState(session) {
  if (session.state === 'opening') return 'Opening';
  if (session.state === 'interrupted') return 'Interrupted';
  if (session.kind === 'workflow' && !['pending', 'running'].includes(session.workflow?.status)) return ({ succeeded: 'Succeeded', failed: 'Failed', cancelled: 'Cancelled', suspended: 'Suspended', interrupted: 'Interrupted', history: 'Saved workflow session' })[session.workflow?.status] || 'Finished';
  if (session.state !== 'ready') return session.kind === 'agent' ? 'Saved chat' : 'Saved run';
  if (session.inputs.length || session.forms.length) return 'Input needed';
  if (session.suspended) return 'Suspended';
  return session.operation ? 'Working' : 'Ready';
}
function sidebarItem(title, subtitle, glyph) {
  const copy = el('span', undefined, 'work-side-copy'); copy.append(el('span', title, 'work-side-name'), el('span', subtitle, 'work-side-meta'));
  const mark = el('span', undefined, 'work-side-icon'); mark.append(icon(glyph));
  return [mark, copy];
}
function render() {
  const session = current();
  const key = JSON.stringify([selected, sessions.map(item => [item.id, item.kind, item.title, item.naming, sessionState(item), item.processes.filter(process => !terminal(process.state)).length])]);
  if (key !== sessionKey) {
    sessionKey = key;
    const navigationItem = item => {
      const liveCount = item.processes.filter(process => !terminal(process.state)).length;
      const state = sessionState(item);
      const node = button('', () => selectSession(item.id), undefined, 'session work-side-item' + (item.id === selected ? ' active' : ''));
      node.append(...sidebarItem(item.title, `${state}${liveCount ? ` · ${liveCount} active process${liveCount === 1 ? '' : 'es'}` : ''}${item.naming === 'pending' ? ' · naming…' : ''}`, item.kind === 'workflow' ? 'play' : 'chat'));
      node.setAttribute('aria-current', item.id === selected ? 'true' : 'false');
      const dot = el('span', undefined, `work-side-status ${state === 'Working' ? 'busy' : state === 'Input needed' ? 'waiting' : state === 'Interrupted' ? 'error' : ''}`); node.append(dot);
      return node;
    };
    $('#sessions').replaceChildren(...sessions.filter(item => item.kind === 'agent').sort((a, b) => b.createdAt.localeCompare(a.createdAt)).map(navigationItem));
    $('#workflow-sessions').replaceChildren(...sessions.filter(item => item.kind === 'workflow').sort((a, b) => b.createdAt.localeCompare(a.createdAt)).map(navigationItem));
    if (!$('#sessions').children.length) $('#sessions').append(el('p', spec?.shell.kind === 'agent' ? 'Start a new agent conversation' : 'Workflow-only harness', 'work-side-empty'));
    if (!$('#workflow-sessions').children.length) $('#workflow-sessions').append(el('p', 'Run a workflow to start its own session', 'work-side-empty'));
  }
  $('#session-count').textContent = sessions.filter(item => item.kind === 'agent').length;
  $('#workflow-session-count').textContent = sessions.filter(item => item.kind === 'workflow').length;
  $('#new-session').hidden = spec?.shell.kind !== 'agent';
  $('#session-kind').textContent = session ? session.kind === 'agent' ? 'Agent' : 'Workflow execution' : '';
  $('#session-kind').hidden = !session;
  $('#session-title').textContent = session?.title || 'Select a session';
  $('#harness').textContent = spec?.harness || session?.harness || 'Workspace';
  $('#workspace-name').textContent = spec?.harness || session?.harness || 'Your workspace';
  $('#snapshot').textContent = spec ? `snapshot ${(session?.hash || spec.hash).slice(0, 12)}` : '';
  const ready = session?.state === 'ready';
  const status = session ? sessionState(session) : 'Connecting';
  $('#activity').textContent = status; $('#activity').dataset.status = status === 'Interrupted' ? 'error' : ['Working', 'Input needed', 'Suspended'].includes(status) ? 'working' : 'idle';
  const agent = session?.kind === 'agent';
  const savedAgent = agent && ['closed', 'interrupted'].includes(session.state);
  const compatible = canReopen(session);
  $('#chat').hidden = !agent;
  $('#message').disabled = !canMessage(session);
  $('#message').placeholder = compatible ? 'Send a message to continue this saved conversation…' : 'Ask your assistant, or choose a workflow…';
  $('#chat button').disabled = sending || !canMessage(session) || Boolean(session?.operation) || session?.suspended;
  $('#chat-state').textContent = savedAgent ? compatible ? sending ? 'Reopening saved conversation…' : 'Send a message to continue · old processes stay stopped' : 'Read-only history' : session?.operation ? 'Assistant is working…' : 'Work assistant';
  $('#session-notice').hidden = !savedAgent && !session?.continuation && !session?.workflow?.legacy;
  const interruptedCount = session?.managedProcesses.filter(process => process.state === 'interrupted').length || 0;
  const unavailable = spec?.shell.kind !== 'agent' ? 'The current deployment is workflow-only. This saved agent conversation is read-only; choose a workflow to start a new execution.' : !session?.hash ? 'This saved chat has no deployment fingerprint, so it cannot safely be reopened. Its history is preserved.' : `This saved chat uses program ${session.hash.slice(0, 12)}, but the current deployment is ${spec?.hash.slice(0, 12)}. Its history is preserved; start a new agent conversation to use the current program.`;
  $('#session-notice-text').textContent = session?.workflow?.legacy ? 'Legacy workflow session: this history may contain several past runs. Starting a workflow now creates its own isolated execution session.' : savedAgent ? compatible ? `Saved agent conversation. Send a message to restore its memory and continue. Previous managed processes will NOT restart${interruptedCount ? ` (${interruptedCount} interrupted)` : ''}.` : unavailable : `${session?.continuation?.notice || ''}${session?.continuation?.lostProcesses.length ? ` Previous processes: ${session.continuation.lostProcesses.map(process => process.name).join(', ')}.` : ''}`;
  $('#new-agent-from-history').hidden = !savedAgent || compatible || spec?.shell.kind !== 'agent';
  $('#session-notice').classList.toggle('process-loss', Boolean(session?.continuation?.lostProcesses.length));
  $('#stop').hidden = !session?.operation; $('#stop').disabled = !session?.operation;
  $('#resume').hidden = !session?.suspended; $('#resume').disabled = !ready || Boolean(session?.operation);
  $('#rename').disabled = !ready || !agent; $('#close-session').disabled = !ready && session?.state !== 'interrupted';
  $('#trace').disabled = !session;
  $('#identity').textContent = spec ? `${session?.provider || spec.provider}/${session?.model || spec.model}${session ? ` · ↑${session.usage.inputTokens.toLocaleString()} ↓${session.usage.outputTokens.toLocaleString()} tokens` : ''}` : '';
  renderTranscript(); renderInteractions(); renderProcesses();
}
function assistantMessage(text, label = 'DeepClause') {
  const node = el('article', undefined, 'message assistant');
  const heading = el('div', label, 'message-label'); heading.prepend(icon('chat'));
  node.append(heading, markdown(text)); return node;
}
function workflowResult(workflow) {
  const result = workflow.result; const node = el('section', undefined, `result-card ${result.ok ? '' : 'failed'}`);
  const head = el('div', undefined, 'result-head'); head.append(icon('play'), el('span', workflow.name), el('span', result.status, 'result-status')); node.append(head);
  for (const [name, value] of Object.entries(result.outputs || {})) {
    const field = el('div', undefined, 'result-field'); field.append(el('strong', name), typeof value === 'string' ? markdown(value) : el('pre', JSON.stringify(value, null, 2))); node.append(field);
  }
  if (!Object.keys(result.outputs || {}).length && result.ok) node.append(el('div', 'Completed successfully.', 'result-empty'));
  if (result.error) node.append(el('div', result.error, 'result-empty error'));
  return node;
}
function renderTranscript() {
  const transcript = $('#transcript'); const session = current();
  const list = (events.get(selected) || []).filter(record => ['operation_started', 'runtime', 'diagram_finished', 'operation_finished', 'session_interrupted', 'session_continued'].includes(record.kind));
  const key = `${selected}:${list.at(-1)?.seq}:${details}:${session?.operation?.id}:${session?.state}:${Boolean(spec)}`;
  if (key === transcriptKey) return; transcriptKey = key;
  const atBottom = transcript.scrollTop + transcript.clientHeight >= transcript.scrollHeight - 60;
  const nodes = []; let streaming; let streamText = ''; let lastStream;
  const flush = () => { if (streaming) { streaming.replaceChildren(markdown(streamText)); lastStream = streamText; } streaming = undefined; streamText = ''; };
  for (const record of list) {
    if (record.kind === 'operation_started') {
      flush(); lastStream = undefined;
      const op = record.payload;
      if (op.kind === 'chat') { const node = el('article', undefined, 'message user'); node.append(el('div', 'You', 'message-label'), el('div', op.text, 'bubble')); nodes.push(node); }
      else { const node = el('div', undefined, 'operation-card'); const title = el('div', undefined, 'operation-title'); title.append(icon('play'), el('span', op.kind === 'workflow' ? op.name : 'Resume suspension')); node.append(title); if (op.inputs && Object.keys(op.inputs).length) node.append(el('pre', JSON.stringify(op.inputs, null, 2))); nodes.push(node); }
    } else if (record.kind === 'runtime') {
      const event = record.payload;
      if (event.type === 'stream') {
        if (!streaming) { const node = el('article', undefined, 'message assistant'); const heading = el('div', 'DeepClause', 'message-label'); heading.prepend(icon('chat')); streaming = el('div'); node.append(heading, streaming); nodes.push(node); }
        streamText += event.content || ''; continue;
      }
      if (event.type === 'workflow_result') { flush(); nodes.push(workflowResult(event.workflow)); }
      else if (['answer', 'output'].includes(event.type)) { flush(); if (event.content && !(event.type === 'answer' && event.content === lastStream)) nodes.push(assistantMessage(event.content, event.type === 'output' ? 'Output' : 'DeepClause')); lastStream = undefined; }
      else if (event.type === 'error') { flush(); nodes.push(el('div', event.content || 'Execution failed.', 'message error')); }
      else if (event.type === 'tool_call') {
        flush(); const card = el('details', undefined, 'tool-card message'); const summary = el('summary'); summary.append(icon('terminal'), el('span', event.toolName || 'Tool', 'tool-name'), el('span', event.toolSummary || event.toolState || '', 'tool-summary')); card.append(summary, el('pre', JSON.stringify(event.toolResult ?? event.toolArgs ?? event.toolError ?? {}, null, 2), 'tool-output')); nodes.push(card);
      } else if (details && !['form', 'usage'].includes(event.type)) { flush(); nodes.push(el('div', `${event.type}: ${event.content || event.toolSummary || event.toolName || event.taskDescription || ''}`, 'technical')); }
    } else if (record.kind === 'diagram_finished') { flush(); nodes.push(button(`View diagram: ${record.payload.entry}`, () => showDiagram(record.payload), 'diagram', 'btn small')); }
    else if (record.kind === 'operation_finished') { flush(); nodes.push(el('div', `Operation ${record.payload.status}`, `operation-note ${record.payload.status}`)); }
    else if (record.kind === 'session_continued') { flush(); nodes.push(el('div', record.payload.notice, 'operation-note continued')); }
    else if (record.kind === 'session_interrupted') { flush(); nodes.push(el('div', record.payload.reason, 'message error')); }
  }
  flush();
  if (!nodes.length) {
    const welcome = el('div', undefined, 'work-welcome');
    welcome.append(el('div', undefined, 'welcome-mark'), el('span', 'Your harness. Ready to work.', 'eyebrow'), el('h2', spec?.harness || 'Welcome to DeepClause'), markdown(spec?.shell.welcome || 'Start an agent conversation, or choose a workflow to create a dedicated execution session.'), el('p', 'Workflows run exactly as declared. Background processes keep working when you leave.', 'welcome-hint')); nodes.push(welcome);
  }
  if (session?.operation) { const busy = el('div', undefined, 'thinking-indicator'); busy.append(el('span', undefined, 'spinner'), document.createTextNode('Working in this session…')); nodes.push(busy); }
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
    const submit = el('button', 'Answer', 'btn primary');
    form.append(answer, submit, button('Cancel input', () => api(`sessions/${session.id}/inputs/${input.id}`, {}), undefined, 'btn ghost'));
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
    }, undefined, action.name === 'cancel' ? 'btn ghost' : 'btn primary'));
    box.onsubmit = event => event.preventDefault(); nodes.push(box);
  }
  root.replaceChildren(...nodes);
}
function processItems(session) {
  const items = new Map((session?.managedProcesses || []).map(process => [process.id, { ...process, processId: process.id, pid: process.attempt.pid }]));
  for (const process of session?.processes || []) if (process.processId) items.set(process.processId, { ...items.get(process.processId), ...process });
  return [...items.values()];
}
function emptyPanel(title, description, glyph = 'processes') {
  const node = el('div', undefined, 'empty-panel'); node.append(icon(glyph), el('strong', title), el('p', description)); return node;
}
function renderProcesses() {
  const session = current(); const items = processItems(session); const active = items.filter(item => !terminal(item.state)).length;
  $('#process-summary').textContent = `${active} active`; $('#process-count').textContent = active;
  if (items.length && !processSelections.has(selected)) processSelections.set(selected, items.at(-1).processId);
  for (const process of items) if (!terminal(process.state) && !announcedProcesses.has(process.processId)) {
    announcedProcesses.add(process.processId); if (innerWidth > 960) toggleDock(true);
  }
  const key = JSON.stringify([selected, processSelections.get(selected), items, session?.state]);
  if (key !== processKey) {
    processKey = key;
    $('#processes').replaceChildren(...items.map(process => {
      const row = el('div', undefined, 'process-row' + (processSelections.get(selected) === process.processId ? ' selected' : ''));
      const name = button(process.name, () => { processSelections.set(selected, process.processId); renderProcesses(); }, undefined, 'btn name'); name.title = process.name;
      const state = el('span', process.state, 'process-state'); state.dataset.state = process.state;
      row.append(name, state, el('small', process.mailboxDepth === undefined ? 'Saved process record · live details unavailable' : `${(process.registeredAs || []).join(', ')}${process.currentActivity ? ' · ' + process.currentActivity : ''} · queue ${process.mailboxDepth} · ${process.usage?.totalTokens || 0} tokens`));
      row.append(button('Trace', () => showTrace(process.processId), 'trace', 'btn small'));
      if (session.state === 'ready' && !terminal(process.state)) row.append(button('Stop', async () => { if (confirm('Stop this process? Linked processes may also stop. A hard-stop fallback interrupts this entire session.')) { await api(`sessions/${session.id}/processes/${process.processId}/stop`, {}); await refresh(); } }, 'stop', 'btn small danger'));
      return row;
    }));
  }
  renderLogs();
}
let logKey = '';
function renderLogs() {
  const processId = processSelections.get(selected); const root = $('#process-inspector');
  const list = (events.get(selected) || []).filter(event => event.processId === processId);
  const key = `${selected}:${processId}:${list.at(-1)?.seq}:${details}`;
  if (key === logKey) return; logKey = key;
  if (!processId) { root.replaceChildren(emptyPanel('No background processes', 'Processes started by your harness will appear here. They keep running when you switch conversations.')); return; }
  const old = root.querySelector('.process-logs'); const scroll = old?.scrollTop || 0;
  const toolbar = el('div', undefined, 'toolbar');
  const process = processItems(current()).find(item => item.processId === processId);
  toolbar.append(el('strong', process?.name || 'Process output'));
  const followBox = el('input'); followBox.type = 'checkbox'; followBox.checked = follow.get(selected) !== false;
  followBox.onchange = () => { follow.set(selected, followBox.checked); if (followBox.checked) logs.scrollTop = logs.scrollHeight; };
  const followLabel = el('label'); followLabel.append(followBox, document.createTextNode('Follow tail'));
  toolbar.append(followLabel, button('Trace', () => showTrace(processId), 'trace', 'btn ghost small'));
  const logs = el('div', undefined, 'process-logs');
  logs.append(el('small', 'Live output and recent events. Open saved logs for older history.'));
  let stream;
  for (const record of list) {
    const event = record.payload;
    if (record.kind === 'process_registered') { stream = undefined; logs.append(el('div', `── Attempt ${record.attemptId?.slice(0, 10)} ──`, 'log-line')); }
    else if (record.kind === 'process_event' && (details || ['output', 'answer', 'stream', 'exited', 'tool', 'model'].includes(event.type))) {
      if (event.type === 'stream') { if (!stream) { stream = el('div', '', 'log-line'); logs.append(stream); } stream.textContent += event.content || ''; continue; }
      stream = undefined; const line = el('div', event.content || JSON.stringify(event.answer ?? event.reason ?? event.state ?? event), 'log-line'); line.dataset.kind = event.type; logs.append(line);
    }
  }
  toolbar.append(button('Saved logs', async () => {
    const sessionId = selected;
    const loadPage = async after => {
      const page = await api(`events/history?sessionId=${encodeURIComponent(sessionId)}&processId=${encodeURIComponent(processId)}&after=${after}&limit=500`);
      const content = el('div');
      content.append(el('p', 'Saved events, oldest first, up to 500 per page.'), el('pre', page.events.map(record => `[${record.time}] ${record.attemptId || ''} ${record.payload.content || JSON.stringify(record.payload)}`).join('\n')));
      if (page.events.length === 500) content.append(button('Next 500 events', () => loadPage(page.events.at(-1).seq)));
      if (after) content.append(button('Back to first page', () => loadPage(0)));
      modal('Saved process logs', content, true);
    };
    await loadPage(0);
  }, undefined, 'btn small'));
  root.replaceChildren(toolbar, logs); if (followBox.checked) logs.scrollTop = logs.scrollHeight; else logs.scrollTop = scroll;
}
function modal(title, content, wide = false) {
  $('#modal-title').textContent = title; $('#modal-content').replaceChildren(content); $('#modal').classList.toggle('wide', wide); $('#modal-error').hidden = true;
  if (!$('#modal').open) $('#modal').showModal();
}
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
  filter.oninput = draw; draw(); root.append(list); modal(processId ? 'Process execution trace' : 'Session execution trace', root, true);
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
  modal('Diagram: ' + result.entry, root, true);
}
async function diagramFor(entry) {
  const sessionId = selected;
  const result = await api('diagrams', { entry, ...(sessionId ? { sessionId } : {}) });
  if (result.cached) { await showDiagram(result.diagram); return; }
  diagramJob = { id: result.operationId, sessionId };
  const root = el('div'); root.append(el('p', 'Generating a model-assisted diagram…'), button('Cancel generation', () => api(`diagrams/jobs/${result.operationId}/cancel`, {})));
  modal('Diagram', root);
}
function workflow(entry) {
  const form = el('form', undefined, 'workflow-form');
  form.append(el('p', entry.inputs.length ? 'Supply the inputs below. This creates a separate workflow execution session, without an assistant decision.' : 'This workflow has no inputs. Run it in its own execution session.', 'muted'));
  const controls = entry.inputs.map(field => fieldControl({ ...field, required: true, widget: field.type === 'string' ? 'textarea' : undefined }));
  for (const control of controls) form.append(control.node);
  const run = el('button', undefined, 'btn primary'); run.append(icon('play'), document.createTextNode('Run workflow')); form.append(run);
  form.onsubmit = event => {
    event.preventDefault(); if (run.disabled) return; run.disabled = true;
    const inputs = Object.fromEntries(entry.inputs.map((field, index) => [field.name, controls[index].value()]));
    void api(`workflows/${encodeURIComponent(entry.name)}/runs`, { inputs }).then(async result => { $('#modal').close(); sessions.push(result.session); await selectSession(result.sessionId); }).catch(showError).finally(() => { run.disabled = false; });
  };
  modal(entry.name, form);
}
function requestToken(message) {
  return new Promise(resolve => {
    const form = el('form'); const field = el('label', 'Server access token', 'field'); const input = el('input'); input.type = 'password'; input.required = true; input.autocomplete = 'current-password';
    field.append(input); const submit = el('button', 'Connect to workspace', 'btn primary');
    form.append(el('p', message || 'Open the URL printed by deepclause serve, or paste its bearer token here. This is not a model API key.', 'muted'), field, submit);
    form.onsubmit = event => { event.preventDefault(); token = input.value.trim(); sessionStorage.setItem('dc-serve-token', token); $('#modal').close(); $('#modal-close').hidden = false; resolve(); };
    modal('Connect to DeepClause', form); $('#modal-close').hidden = true; input.focus();
  });
}
function showInfo() {
  const root = el('div', undefined, 'harness-info');
  root.append(el('p', `${spec.harness} · ${spec.provider}/${spec.model}`), el('h3', 'Assistant tools'));
  const tools = el('div', undefined, 'work-side-list'); tools.id = 'tools';
  for (const entry of spec.shell.tools) {
    const row = el('div', undefined, 'entry work-side-row'); const copy = el('div', undefined, 'work-side-item');
    copy.append(...sidebarItem(entry.name, entry.description || entry.goal, 'tools'));
    const diagram = button('', () => diagramFor(entry.goal), 'diagram', 'btn ghost icon-only'); diagram.title = `Diagram: ${entry.name}`; diagram.setAttribute('aria-label', diagram.title);
    row.append(copy, diagram); tools.append(row);
  }
  if (!tools.children.length) tools.append(el('p', 'No declared assistant tools', 'muted'));
  root.append(tools, el('h3', 'Host capabilities'));
  const capabilities = el('div', undefined, 'work-side-list'); capabilities.id = 'host-tools';
  const names = new Set([...(spec.capabilities.tools || []), ...(spec.shell.hostTools || []).filter(name => name !== 'execute')]);
  capabilities.replaceChildren(...[...names].map(name => {
    const available = spec.capabilities.tools.includes(name) || name === 'show_image';
    const node = el('div', undefined, 'host-capability' + (available ? '' : ' unavailable'));
    const copy = el('div'); copy.append(el('strong', name), el('small', !available ? 'Disabled by the host (--no-tools)' : spec.shell.hostTools?.includes(name) ? 'Assistant + DML' : 'Available to DML'));
    node.append(icon('terminal'), copy); return node;
  }));
  if (!names.size) capabilities.append(el('p', 'Host tools disabled', 'muted'));
  root.append(capabilities, el('p', spec.capabilities.sandbox ? 'Host commands use the configured sandbox.' : 'Trusted shared workspace — not a security sandbox.', 'muted'));
  modal('Harness info', root);
}
async function boot() {
  let authMessage;
  for (;;) {
    if (!token) await requestToken(authMessage);
    try { spec = await api('harness'); break; }
    catch (error) { if (error.status !== 401) throw error; token = ''; authMessage = 'That token is no longer valid. Use the token from the current server startup URL.'; }
  }
  document.title = `${spec.harness} · DeepClause Work`;
  if (!spec.persistenceAvailable || spec.diagnostics.length) showError([...spec.diagnostics, ...(!spec.persistenceAvailable ? ['Event persistence unavailable.'] : [])].join('\n'));
  const diagramButton = entry => { const node = button('', () => diagramFor(entry.goal), 'diagram', 'btn ghost icon-only work-side-viz'); node.title = `Diagram: ${entry.name}`; node.setAttribute('aria-label', node.title); return node; };
  $('#workflows').replaceChildren(...spec.shell.workflows.map(entry => {
    const node = el('div', undefined, 'entry work-side-row'); const run = button('', () => workflow(entry), undefined, 'work-side-item');
    run.append(...sidebarItem(entry.name, entry.inputs.length ? entry.inputs.map(input => `${input.name}: ${input.type}`).join(' · ') : 'No inputs · ready to run', 'play')); node.append(run, diagramButton(entry)); return node;
  }));
  $('#workflow-count').textContent = spec.shell.workflows.length;
  if (!spec.shell.workflows.length) $('#workflows').append(el('p', 'No declared workflows', 'work-side-empty'));
  $('#boundary').textContent = spec.capabilities.sandbox ? 'Sandboxed host tools' : 'Trusted workspace · not a sandbox';
  toggleDock(dockOpen);
  await refresh(); if (selected) await selectSession(selected);
  void feed();
}
async function feed() {
  for (;;) {
    try {
      const response = await fetch(`/api/events?after=${cursor}`, { headers: { Authorization: 'Bearer ' + token } });
      if (!response.ok || !response.body) throw new Error('Event connection refused');
      $('#connection').textContent = 'Connected'; $('#connection').dataset.state = 'connected';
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
    } catch (error) { /* Reconnect using the cursor; disconnect never cancels work. */ }
    $('#connection').textContent = 'Reconnecting…'; $('#connection').dataset.state = 'connecting';
    await new Promise(resolve => setTimeout(resolve, 1500));
  }
}
$('#new-session').onclick = async () => {
  $('#new-session').disabled = true;
  try { const session = await api('sessions', {}); sessions.push(session); await selectSession(session.id); }
  catch (error) { showError(error); } finally { $('#new-session').disabled = false; }
};
$('#info').onclick = showInfo;
$('#new-agent-from-history').onclick = () => $('#new-session').click();
$('#details').onclick = () => { details = !details; $('#details').replaceChildren(icon('details'), document.createTextNode(details ? 'Hide details' : 'Details')); $('#details').setAttribute('aria-pressed', String(details)); renderTranscript(); renderLogs(); };
$('#trace').onclick = () => showTrace().catch(showError);
$('#rename').onclick = () => {
  const sessionId = selected; const form = el('form'); const field = el('label', 'Session name', 'field'); const input = el('input'); input.value = current()?.title || ''; input.required = true; input.maxLength = 120; field.append(input); form.append(field, el('button', 'Save name', 'btn primary'));
  form.onsubmit = event => { event.preventDefault(); void api(`sessions/${sessionId}`, { title: input.value }, 'PATCH').then(() => { $('#modal').close(); return refresh(); }).catch(showError); };
  modal('Rename session', form); input.select();
};
$('#close-session').onclick = () => { if (confirm('Close this session and stop ALL its processes?')) void api(`sessions/${selected}`, undefined, 'DELETE').then(refresh).catch(showError); };
$('#stop').onclick = () => api(`sessions/${selected}/cancel`, { operationId: current()?.operation?.id }).then(refresh).catch(showError);
$('#resume').onclick = () => api(`sessions/${selected}/operations`, { kind: 'resume' }).then(refresh).catch(showError);
$('#modal-close').onclick = () => $('#modal').close();
$('#modal').addEventListener('cancel', event => { if ($('#modal-close').hidden) event.preventDefault(); });
$('#modal').addEventListener('close', () => { if (currentImage) { URL.revokeObjectURL(currentImage); currentImage = undefined; } });
$('#dismiss-warning').onclick = () => { $('#warning-bar').hidden = true; $('#warning').textContent = ''; };
$('#sidebar-toggle').onclick = () => toggleNav(); $('#process-toggle').onclick = () => toggleDock(); $('#dock-close').onclick = () => toggleDock(false);
$('#pane-backdrop').onclick = () => { toggleNav(false); toggleDock(false); };
window.addEventListener('resize', syncPanels);
document.addEventListener('keydown', event => { if (event.key === 'Escape' && !$('#modal').open) { toggleNav(false); toggleDock(false); } });
$('#message').oninput = () => { drafts.set(selected, $('#message').value); $('#message').style.height = 'auto'; $('#message').style.height = Math.min($('#message').scrollHeight, 180) + 'px'; };
$('#message').onkeydown = event => { if (event.key === 'Enter' && !event.shiftKey && !event.isComposing) { event.preventDefault(); if (!$('#chat button').disabled && $('#message').value.trim()) $('#chat').requestSubmit(); } };
$('#chat').onsubmit = async event => {
  event.preventDefault(); if (sending || !canMessage(current()) || current()?.operation || current()?.suspended) return;
  const sessionId = selected; const text = $('#message').value; if (!text.trim()) return;
  sending = true; render();
  try {
    await api(`sessions/${sessionId}/operations`, { kind: 'chat', text }); drafts.delete(sessionId);
    if (selected === sessionId && $('#message').value === text) { $('#message').value = ''; $('#message').style.height = 'auto'; }
    await refresh();
  } catch (error) { showError(error); } finally { sending = false; render(); }
};
// Periodically refresh badges and persistence warnings even without foreground events.
setInterval(() => { if (spec) { void refresh().catch(() => {}); void api('harness').then(info => { if (!info.persistenceAvailable) showError('Event persistence unavailable; execution continues.'); }).catch(() => {}); } }, 5000);
void boot().catch(showError);
