// Work-only client. Runtime policy stays on the server. App previews use an
// isolated origin with no bearer token, parent messaging or SDK bridge.
import { icon, decorate } from '/icons.js';
import { markdown,configureFileRenderer } from '/markdown.js';
import {createAuthoringPanel,versionFilesSection} from '/authoring.js';
let fileRibbon=file=>{const node=document.createElement('span');node.textContent=file.path;return node;};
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
let workflowEntries=[];
let authorRefreshTimer,dockTab='processes',runSelection,runKey='';
let sessions = [];
let selected = sessionStorage.getItem('dc-serve-session');
let details = false;
let cursor = 0;
let diagramJob;
let currentImage;
const events = new Map();
const deletedAgents=new Set();
const loadedSessions = new Set();
const processSelections = new Map();
const follow = new Map();
let backgroundRead = {};
try { const saved = JSON.parse(localStorage.getItem('dc-serve-background-read') || '{}'); if (saved && typeof saved === 'object' && !Array.isArray(saved)) backgroundRead = Object.fromEntries(Object.entries(saved).filter(([,count]) => Number.isSafeInteger(count) && count >= 0).slice(-512)); } catch { /* Ignore invalid local view state. */ }
const backgroundUnread = session => Math.max(0, (session.backgroundMessages || 0) - (backgroundRead[session.id] || 0));
function markBackgroundRead() {
  const session = current(), transcript = $('#transcript');
  if (!session || document.hidden || !loadedSessions.has(session.id) || transcript.dataset.session !== session.id || !transcript.querySelector('.message.background') || transcript.scrollTop + transcript.clientHeight < transcript.scrollHeight - 60 || !backgroundUnread(session)) return;
  backgroundRead[session.id] = session.backgroundMessages || 0;
  backgroundRead = Object.fromEntries(Object.entries(backgroundRead).slice(-512));
  try { localStorage.setItem('dc-serve-background-read', JSON.stringify(backgroundRead)); } catch { /* Storage may be disabled. */ }
  sessionKey = ''; setTimeout(() => render(), 0);
}
const drafts = new Map();
const pendingAttachments = [];
const MAX_ATTACHMENTS = 5;
function formatBytes(bytes) {
  const size = Number(bytes) || 0;
  if (size < 1024) return `${size} B`;
  if (size < 1024 * 1024) return `${(size / 1024).toFixed(1)} KB`;
  return `${(size / 1024 / 1024).toFixed(1)} MB`;
}
function attachmentChips(attachments, { removable = false } = {}) {
  const row = el('div', undefined, 'attachments');
  attachments.forEach((file, index) => {
    const chip = el('span', undefined, 'attachment-chip');
    const open = el('button', file.name || file.path, 'attachment-open');
    open.type = 'button'; open.title = file.path;
    open.onclick = () => downloadFile({ path: file.path, name: file.name || file.path });
    chip.append(open, el('small', formatBytes(file.size)));
    if (removable) {
      const remove = el('button', '×', 'attachment-remove'); remove.type = 'button';
      remove.setAttribute('aria-label', `Remove ${file.name || file.path}`);
      remove.onclick = () => { pendingAttachments.splice(index, 1); renderPendingAttachments(); };
      chip.append(remove);
    }
    row.append(chip);
  });
  return row;
}
function renderPendingAttachments() {
  const box = $('#attachments');
  window.__attachRender = pendingAttachments.length;
  if (!pendingAttachments.length) { box.hidden = true; box.replaceChildren(); return; }
  box.hidden = false;
  box.replaceChildren(attachmentChips(pendingAttachments, { removable: true }));
  for (const file of pendingAttachments) if (file.mimeType && /^(image|video)\//.test(file.mimeType)) {
    box.append(mediaFigure(selected, { path: file.path, mimeType: file.mimeType, caption: file.name }, { compact: true }));
  }
}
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
function toggleDock(open = !dockOpen,tab=dockTab) {
  dockTab=tab;dockOpen = open; localStorage.setItem('dc-serve-dock', String(open));
  $('#layout').classList.toggle('dock-open', open);$('#process-section').classList.toggle('runs-view',tab==='runs');
  $('#process-toggle').setAttribute('aria-expanded', String(open && tab==='processes'));$('#runs-toggle').setAttribute('aria-expanded',String(open && tab==='runs'));
  $('#dock-process-tab').setAttribute('aria-pressed',String(tab==='processes'));$('#dock-runs-tab').setAttribute('aria-pressed',String(tab==='runs'));
  $('#workflow-run-pane').hidden=tab!=='runs';$('#processes').hidden=tab==='runs';$('#process-inspector').hidden=tab==='runs';$('#process-summary').hidden=tab==='runs';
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
  frame = requestAnimationFrame(() => { frame = undefined; renderTranscript(); renderLogs();renderRuns(); });
}
async function api(url, body, method = body === undefined ? 'GET' : 'POST') {
  const response = await fetch('/api/' + url, { method, headers: { Authorization: 'Bearer ' + token, ...(body === undefined ? {} : { 'Content-Type': 'application/json' }) }, body: body === undefined ? undefined : JSON.stringify(body) });
  const result = await response.json();
  if (!response.ok) throw Object.assign(new Error(result.error || response.statusText), { status: response.status });
  return result;
}
const current = () => sessions.find(session => session.id === selected);
const authorPanel=createAuthoringPanel({api,el,button,current,modal,showError,withAuthorLoading,onRefresh:async()=>{await refresh();await loadWorkflows();},onSelect:selectSession,onDiagram:(entry,id)=>diagramFor({...entry,draftSessionId:id})});
const agentLabel=agent=>agent.title+(sessions.filter(item=>item.kind==='agent' && item.title===agent.title).length>1 ? ' · '+agent.id.slice(-6) : '');
const canReopen = session => session?.kind === 'agent' && ['closed', 'interrupted'].includes(session.state) && (session.mode==='develop' || session.template==='workflow-results' || (session.hash === spec?.hash && spec?.shell.kind === 'agent'));
const canMessage = session => session?.kind === 'agent' && (session.state === 'ready' || canReopen(session));
async function refresh() {
  const result = await api('sessions'); sessions = result.sessions.filter(item=>!deletedAgents.has(item.id));
  if (!sessions.some(session => session.id === selected)) selected = sessions.find(session => session.kind === 'agent' && session.state === 'ready')?.id || sessions.at(-1)?.id;
  render();
}
function scheduleRefresh() { if (!refreshTimer) refreshTimer = setTimeout(() => { refreshTimer = undefined; void refresh().catch(showError); }, 150); }
function accept(event, redraw = true) {
  if (redraw) cursor = Math.max(cursor, event.seq);
  if(event.kind==='session_deleted'){
    const id=event.payload.id;
    for(const dialog of document.querySelectorAll('dialog'))if(dialog.dataset.ownerSession===id){dialog.close();if(dialog.id==='modal'){$('#modal-content').replaceChildren();$('#modal-title').textContent='';$('#modal-error').textContent='';$('#modal-error').hidden=true;}}
    authorPanel.forget(id);deletedAgents.add(id);sessions=sessions.filter(item=>item.id!==id);events.delete(id);drafts.delete(id);scrollPositions.delete(id);loadedSessions.delete(id);processSelections.delete(id);follow.delete(id);delete backgroundRead[id];
    try{localStorage.setItem('dc-serve-background-read',JSON.stringify(backgroundRead));}catch{}
    if(selected===id){selected=undefined;sessionStorage.removeItem('dc-serve-session');$('#message').value='';$('#warning').textContent='';$('#warning-bar').hidden=true;transcriptKey='';processKey='';}scheduleRefresh();
  }
  if(event.sessionId && deletedAgents.has(event.sessionId))return;
  if (seen.has(event.seq)) return;
  seen.add(event.seq); if (seen.size > 10000) seen.delete(seen.values().next().value);
  if (event.sessionId) {
    const list = events.get(event.sessionId) || []; list.push(event);
    if (list.length > 3000) list.splice(0, list.length - 3000);
    list.sort((a, b) => a.seq - b.seq);
    events.set(event.sessionId, list);
  }
  if (redraw && event.kind === 'workflow_catalog_updated') void loadWorkflows().catch(showError);
  if(redraw && event.sessionId===selected && current()?.mode==='develop' && ['session_updated','operation_finished','harness_updated'].includes(event.kind) && !authorRefreshTimer)authorRefreshTimer=setTimeout(()=>{authorRefreshTimer=undefined;void authorPanel.load(current(),true);},200);
  if (redraw && event.kind === 'diagram_finished' && diagramJob?.id === event.operationId) { diagramJob = undefined; void showDiagram(event.payload).catch(showError); }
  if (redraw && event.kind === 'diagram_failed' && diagramJob?.id === event.operationId) { diagramJob = undefined; showError(event.payload.error); }
  if (redraw && (event.sessionId === selected || event.sessionId===runSelection)) scheduleDraw();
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
  if(deletedAgents.has(id))return;
  if (selected) { drafts.set(selected, message.value); scrollPositions.set(selected, $('#transcript').scrollTop); }
  if ($('#modal').dataset.appSession) $('#modal').close();
  selected = id;$('#author-workspace').classList.remove('show-code');$('#source').replaceChildren(icon('edit'),document.createTextNode('Code'));restoreScroll = true; transcriptKey = ''; processKey = ''; toggleNav(false);
  sessionStorage.setItem('dc-serve-session', id); message.value = drafts.get(id) || '';
  pendingAttachments.splice(0); renderPendingAttachments();
  if (!loadedSessions.has(id)) { await loadHistory(id); loadedSessions.add(id); }
  await refresh();
}
const terminal = state => ['done', 'crashed', 'killed', 'interrupted'].includes(state);
function sessionState(session) {
  if (session.state === 'opening') return 'Opening';
  if (session.state === 'interrupted') return 'Interrupted';
  if (session.kind === 'workflow' && !['pending', 'running'].includes(session.workflow?.status)) return ({ succeeded: 'Succeeded', failed: 'Failed', cancelled: 'Cancelled', suspended: 'Suspended', interrupted: 'Interrupted', history: 'Saved workflow session' })[session.workflow?.status] || 'Finished';
  if (session.state !== 'ready') return session.kind === 'agent' ? 'Saved Agent' : 'Saved run';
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
  const key = JSON.stringify([selected, sessions.map(item => [item.id, item.kind, item.title, item.naming, backgroundUnread(item), sessionState(item), item.processes.filter(process => !terminal(process.state)).length,item.authoring?.baseRevision,item.authoring?.workflowId,item.mode])]);
  if (key !== sessionKey) {
    sessionKey = key;
    const navigationItem = item => {
      const liveCount = item.processes.filter(process => !terminal(process.state)).length;
      const state = sessionState(item);
      const node = button('', () => selectSession(item.id), undefined, 'session work-side-item' + (item.id === selected ? ' active' : ''));
      node.append(...sidebarItem(item.title, `${state}${backgroundUnread(item) ? ` · ${backgroundUnread(item)} unread background` : ''}${liveCount ? ` · ${liveCount} active process${liveCount === 1 ? '' : 'es'}` : ''}${item.naming === 'pending' ? ' · naming…' : ''}`, item.kind === 'workflow' ? 'play' : 'chat'));
      if (item.summary) node.title=item.summary;
      node.setAttribute('aria-current', item.id === selected ? 'true' : 'false');
      const dot = el('span', undefined, `work-side-status ${state === 'Working' ? 'busy' : state === 'Input needed' ? 'waiting' : state === 'Interrupted' ? 'error' : ''}`); node.append(dot);
      return node;
    };
    $('#sessions').replaceChildren(...sessions.filter(item => item.kind === 'agent' && item.mode!=='develop').sort((a, b) => b.createdAt.localeCompare(a.createdAt)).map(navigationItem));
    renderWorkflowTree();
    if (!$('#sessions').children.length) $('#sessions').append(el('p', spec?.shell.kind === 'agent' ? 'Start a new Agent' : 'Workflow-only harness', 'work-side-empty'));
  }
  $('#session-count').textContent = sessions.filter(item => item.kind === 'agent' && item.mode!=='develop').length;
  $('#workflow-session-count').textContent = sessions.filter(item => item.kind === 'workflow').length;
  $('#new-session').hidden = spec?.shell.kind !== 'agent' && !spec?.capabilities.agentManagement;
  $('#session-kind').textContent = session ? session.mode==='develop' ? 'Workflow author' : session.kind === 'agent' ? `Agent${session.allowMessages ? ' · Incoming messages enabled' : ''}` : `Workflow execution${session.workflow?.version ? ` · v${session.workflow.version}` : ''}` : '';
  $('#workflow-settings').hidden=session?.mode!=='develop' || !spec?.capabilities.authoringWorkspace;$('#workflow-settings').disabled=!readyForAuthor(session);
  $('#rename').hidden=session?.mode==='develop';$('#close-session').hidden=session?.mode==='develop';
  $('#source').hidden=session?.mode!=='develop'; $('#source').disabled=!readyForAuthor(session);
  $('#test-workflow').hidden=session?.mode!=='develop'; $('#test-workflow').disabled=!readyForAuthor(session);
  $('#session-kind').hidden = !session;
  $('#session-title').textContent = session?.title || 'Select an Agent';
  $('#session-title').title=session?.summary || '';
  const explanation=session?.mode==='develop' ? 'Discuss the workflow with the author in chat: inputs, reused workflows, steps, evidence and tests. Agree on a plan before implementation. You can also edit DML beside the conversation; valid commits publish a revision, and tests are explicit.' : session?.kind==='agent' ? session.summary || spec?.shell.welcome || 'Your workspace Agent. Ask for help, run a workflow, or enable incoming messages in Agent settings for background follow-up.' : 'An isolated workflow run with pinned code, inputs and results.';
  $('#agent-summary').textContent=explanation;$('#agent-summary').hidden=!session;
  $('#author-workspace').classList.toggle('author-mode',Boolean(spec?.capabilities.authoringWorkspace && session?.mode==='develop'));void authorPanel.load(spec?.capabilities.authoringWorkspace ? session : undefined).catch(showError);
  const ready = session?.state === 'ready';
  const status = session ? sessionState(session) : 'Connecting';
  $('#activity').textContent = status; $('#activity').dataset.status = status === 'Interrupted' ? 'error' : ['Working', 'Input needed', 'Suspended'].includes(status) ? 'working' : 'idle';
  const agent = session?.kind === 'agent';
  const savedAgent = agent && ['closed', 'interrupted'].includes(session.state);
  const compatible = canReopen(session);
  $('#chat').hidden = !agent;
  document.querySelector('label[for="message"]').textContent=session?.mode==='develop' ? 'Message the workflow author' : 'Message the Agent';
  $('#message').disabled = !canMessage(session);
  $('#message').placeholder = session?.mode==='develop' ? 'Discuss what this workflow should do…' : compatible ? 'Send a message to continue this saved conversation…' : 'Ask your assistant, or choose a workflow…';
  $('#chat button').disabled = sending || !canMessage(session) || Boolean(session?.operation) || session?.suspended;
  $('#chat-state').textContent = session?.mode==='develop' ? session.authoring?.error ? `Activation blocked: ${session.authoring.error}` : `${session.authoring?.version ? `Based on published v${session.authoring.version} · ` : 'Unpublished draft · '}Draft source · real host execution` : savedAgent ? compatible ? sending ? 'Reopening saved conversation…' : 'Send a message to continue · old processes stay stopped' : 'Read-only history' : session?.operation ? 'Assistant is working…' : 'Work assistant';
  $('#session-notice').hidden = !savedAgent && !session?.continuation && !session?.workflow?.legacy;
  const interruptedCount = session?.managedProcesses.filter(process => process.state === 'interrupted').length || 0;
  const unavailable = spec?.shell.kind !== 'agent' ? 'The current deployment is workflow-only. This saved agent conversation is read-only; choose a workflow to start a new execution.' : !session?.hash ? 'This saved chat has no deployment fingerprint, so it cannot safely be reopened. Its history is preserved.' : `This saved chat uses program ${session.hash.slice(0, 12)}, but the current deployment is ${spec?.hash.slice(0, 12)}. Its history is preserved; start a new agent conversation to use the current program.`;
  $('#session-notice-text').textContent = session?.workflow?.legacy ? 'Legacy workflow session: this history may contain several past runs. Starting a workflow now creates its own isolated execution session.' : savedAgent ? compatible ? `Saved agent conversation. Send a message to restore its memory and continue. Previous managed processes will NOT restart${interruptedCount ? ` (${interruptedCount} interrupted)` : ''}.` : unavailable : `${session?.continuation?.notice || ''}${session?.continuation?.lostProcesses.length ? ` Previous processes: ${session.continuation.lostProcesses.map(process => process.name).join(', ')}.` : ''}`;
  $('#new-agent-from-history').hidden = !savedAgent || compatible || spec?.shell.kind !== 'agent';
  $('#session-notice').classList.toggle('process-loss', Boolean(session?.continuation?.lostProcesses.length));
  $('#stop').hidden = !session?.operation; $('#stop').disabled = !session?.operation;
  $('#resume').hidden = !session?.suspended; $('#resume').disabled = !ready || Boolean(session?.operation);
  $('#rename').disabled = !agent || (!spec?.capabilities.agentManagement && !ready);$('#rename').title=spec?.capabilities.agentManagement ? 'Agent settings' : 'Rename Agent';
  $('#delete-agent').hidden=!agent || session?.mode==='develop' || !spec?.capabilities.agentManagement;$('#delete-agent').disabled=!agent;
  $('#close-session').disabled = !ready && session?.state !== 'interrupted';
  $('#trace').disabled = !session;
  $('#apps').hidden = session?.mode==='develop' || !spec?.capabilities.appPreviews; $('#apps').disabled = !ready;
  if ($('#modal').dataset.appSession === session?.id && !ready) $('#modal').close();
  $('#identity').textContent = spec ? `${session?.provider || spec.provider}/${session?.model || spec.model}${session ? ` · ↑${session.usage.inputTokens.toLocaleString()} ↓${session.usage.outputTokens.toLocaleString()} tokens` : ''}` : '';
  renderTranscript(); renderInteractions(); renderProcesses();renderRuns();
}
function assistantMessage(text, label = 'DeepClause') {
  const node = el('article', undefined, 'message assistant');
  const heading = el('div', label, 'message-label'); heading.prepend(icon('chat'));
  node.append(heading, markdown(text)); return node;
}
async function openRun(id){runSelection=id;runKey='';if(!loadedSessions.has(id)){await loadHistory(id);loadedSessions.add(id);}toggleDock(true,'runs');renderRuns();}
function renderRuns(){
  const all=sessions.filter(item=>item.kind==='workflow').sort((a,b)=>b.createdAt.localeCompare(a.createdAt)),filter=$('#run-filter').value;
  const active=item=>Boolean(item.operation)||['pending','running','suspended'].includes(item.workflow?.status);
  const runs=all.filter(item=>filter==='all' || (filter==='active' ? active(item) : filter==='failed' ? ['failed','interrupted','cancelled'].includes(item.workflow?.status) : !active(item))).slice(0,200);
  const downloads=(events.get(runSelection)||[]).filter(e=>e.payload?.type==='download');
  const key=JSON.stringify([runSelection,filter,downloads.length,runs.map(r=>[r.id,r.workflow?.status,r.workflow?.finishedAt,Boolean(r.operation)])]);if(key===runKey)return;runKey=key;
  const table=$('#workflow-runs');table.replaceChildren();
  for(const run of runs){const row=el('tr');row.classList.toggle('active',run.id===runSelection);row.dataset.runId=run.id;const name=el('td');name.append(el('strong',run.workflow?.name || run.title),el('small',run.workflow?.version ? `v${run.workflow.version}` : 'Bundled workflow'));row.append(name,el('td',sessionState(run),'run-status'),el('td',new Date(run.createdAt).toLocaleTimeString()));const actions=el('td');actions.append(button('View',()=>openRun(run.id),undefined,'btn ghost small'));if(run.operation)actions.append(button('Stop',()=>api(`sessions/${run.id}/cancel`,{operationId:run.operation.id}).then(refresh),'stop','btn ghost small'));row.append(actions);table.append(row);}
  if(!runs.length){const row=el('tr'),cell=el('td','No workflow runs match this filter.','muted');cell.colSpan=4;row.append(cell);table.append(row);}
  $('#workflow-run-pane .run-details')?.remove();const run=all.find(item=>item.id===runSelection);if(run){const detail=el('section',undefined,'run-details');detail.append(el('h3',run.workflow?.name || run.title),el('p',sessionState(run)));if(run.workflow?.inputs)detail.append(el('details',undefined,'run-inputs'));const inputs=detail.querySelector('.run-inputs');if(inputs)inputs.append(el('summary','Inputs'),el('pre',JSON.stringify(run.workflow.inputs,null,2)));if(run.workflow?.result)detail.append(workflowResult(run.workflow));for(const file of new Map(downloads.filter(event=>event.payload.download?.path).map(event=>[event.payload.download.path,event.payload.download])).values())detail.append(fileRibbon(file));detail.append(button('Open full run',()=>selectSession(run.id),'play','btn small'));$('#workflow-run-pane').append(detail);}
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

// ---- tool pills ----------------------------------------------------------
let toolTimer;
const toolOpen = new Set();
let reasoningOpen = true;
const formatElapsed = ms => ms < 1000 ? `${ms} ms` : `${(ms / 1000).toFixed(1)} s`;
const toolQuote = value => /^[A-Za-z0-9_@%+=:,./-]+$/.test(value) ? value : JSON.stringify(value);
function startToolTimer() {
  if (toolTimer) return;
  toolTimer = setInterval(() => {
    for (const node of document.querySelectorAll('[data-tool-elapsed]')) {
      const since = Number(node.dataset.toolElapsed);
      if (Number.isFinite(since)) node.textContent = formatElapsed(Date.now() - since);
    }
  }, 500);
}
function stopToolTimer() { if (toolTimer) { clearInterval(toolTimer); toolTimer = undefined; } }

/** Correlate the starting/completed events of one tool call into one record. */
function collectToolCalls(list) {
  const calls = [], byStart = new Map(), pending = new Map();
  for (const record of list) {
    if (record.kind !== 'runtime' || record.payload?.type !== 'tool_call') continue;
    const event = record.payload;
    const bucket = `${event.frameId || ''}|${event.toolName || 'tool'}`;
    if (event.toolState === 'starting') {
      const call = { startSeq: record.seq, name: event.toolName || 'tool', args: event.toolArgs ?? {},
        startedAt: Date.parse(record.time) || Date.now(), state: 'running' };
      calls.push(call); byStart.set(record.seq, call);
      const queue = pending.get(bucket) ?? []; queue.push(call); pending.set(bucket, queue);
    } else {
      const queue = pending.get(bucket) ?? [];
      const call = queue.shift();
      if (!call) continue;
      call.state = event.toolState === 'completed' ? 'done' : 'failed';
      call.duration = event.toolDurationMs;
      call.summary = event.toolSummary;
      call.exitCode = event.toolExitCode;
      call.result = event.toolResult;
      call.error = event.toolError;
      if (event.toolArgs) call.args = event.toolArgs;
      call.finishedAt = Date.parse(record.time) || (call.startedAt + (call.duration ?? 0));
    }
  }
  return { calls, byStart };
}

function toolOutputBlock(text, label) {
  const value = String(text ?? '');
  if (!value) return null;
  const lines = value.split('\n');
  const MAX_LINES = 60, MAX_CHARS = 4000;
  const truncated = value.length > MAX_CHARS || lines.length > MAX_LINES;
  if (!truncated) return el('pre', value, 'tool-output');
  const head = lines.slice(0, MAX_LINES).join('\n').slice(0, MAX_CHARS);
  const box = el('div', undefined, 'tool-output-wrap');
  const pre = el('pre', head, 'tool-output');
  const more = button(`Show all (${lines.length} lines, ${formatBytes(new Blob([value]).size)})`, () => {
    pre.textContent = value;
    more.remove();
  }, undefined, 'btn small');
  box.append(label ? el('small', label, 'muted') : document.createTextNode(''), pre, more);
  return box;
}

function toolBadge(call) {
  const bash = call.name === 'bash';
  const badge = el('details', undefined, `tool-badge ${call.state}`);
  badge.open = toolOpen.has(call.startSeq);
  badge.addEventListener('toggle', () => { if (!badge.isConnected) return; if (badge.open) toolOpen.add(call.startSeq); else toolOpen.delete(call.startSeq); });
  const summary = el('summary');
  const stateIcon = call.state === 'running'
    ? el('span', undefined, 'spinner tool-spinner')
    : icon(call.state === 'done' ? 'play' : 'stop');
  summary.append(stateIcon, el('span', call.name, 'tool-badge-name'));
  if (call.state === 'running') {
    const elapsed = el('span', formatElapsed(Date.now() - call.startedAt), 'tool-elapsed');
    elapsed.dataset.toolElapsed = String(call.startedAt);
    summary.append(elapsed);
  } else {
    const bits = [];
    if (typeof call.duration === 'number') bits.push(formatElapsed(call.duration));
    if (bash && typeof call.exitCode === 'number') bits.push(`exit ${call.exitCode}`);
    summary.append(el('span', bits.join(' · '), 'tool-meta'));
  }
  badge.append(summary);

  const body = el('div', undefined, 'tool-body');
  const args = call.args ?? {};
  if (bash) {
    const command = Array.isArray(args.argv) ? args.argv.map(item => toolQuote(String(item))).join(' ') : String(args.command ?? '');
    if (command) { const line = el('code', command, 'tool-command'); line.title = 'Command'; body.append(line); }
    if (call.state === 'failed' && call.error) body.append(el('pre', String(call.error), 'tool-output tool-error'));
    const stdout = toolOutputBlock(call.result?.stdout, 'stdout');
    const stderr = toolOutputBlock(call.result?.stderr, 'stderr');
    if (stdout) body.append(stdout);
    if (stderr) body.append(stderr);
    if (!stdout && !stderr && call.state === 'done') body.append(el('small', 'No output.', 'muted'));
    if (call.state === 'running') body.append(el('small', 'Running…', 'muted'));
  } else {
    if (Object.keys(args).length) body.append(el('pre', JSON.stringify(args, null, 2), 'tool-output'));
    if (call.error) body.append(el('pre', String(call.error), 'tool-output tool-error'));
    else if (call.result !== undefined) body.append(el('pre', JSON.stringify(call.result, null, 2), 'tool-output'));
    if (call.state === 'running') body.append(el('small', 'Running…', 'muted'));
  }
  badge.append(body);
  return badge;
}


// ---- inline media and HTML mini-apps -------------------------------------
async function mediaUrl(sessionId, path) {
  const result = await api(`sessions/${sessionId}/media`, { path });
  return result.url;
}
async function htmlUrl(sessionId, path) {
  const result = await api(`sessions/${sessionId}/html`, { path });
  return result.url;
}
function mediaFigure(sessionId, media, { compact = false } = {}) {
  const figure = el('figure', undefined, compact ? 'media-figure compact' : 'media-figure');
  const mime = String(media.mimeType || '');
  const video = mime.startsWith('video/');
  const node = el(video ? 'video' : 'img');
  if (video) { node.controls = true; node.playsInline = true; node.preload = 'metadata'; }
  node.alt = media.caption || media.path || 'media';
  node.loading = 'lazy';
  // Prefer a token URL (small events, Range for video); inline data is a fallback.
  if (media.path) mediaUrl(sessionId, media.path)
    .then(url => { node.src = url; })
    .catch(error => { figure.replaceChildren(el('p', `Media unavailable: ${error.message}`, 'muted')); });
  else if (media.data) node.src = `data:${mime || 'image/png'};base64,${media.data}`;
  else return el('p', 'Media unavailable.', 'muted');
  if (media.caption) figure.append(el('figcaption', media.caption, 'media-caption'));
  figure.prepend(node);
  node.onclick = () => {
    if (video) return;
    const view = el('div'); const big = el('img'); big.src = node.src; big.alt = node.alt;
    view.append(big); modal(media.caption || 'Media', view, true);
  };
  return figure;
}
function htmlBlock(sessionId, html) {
  const host = el('section', undefined, 'html-block');
  const title = el('div', undefined, 'html-caption');
  const frame = el('iframe');
  frame.sandbox = 'allow-scripts'; frame.referrerPolicy = 'no-referrer'; frame.loading = 'lazy';
  frame.title = html.caption || html.path || 'HTML miniapp';
  const open = el('a', 'Open in new tab', 'html-open'); open.target = '_blank'; open.rel = 'noopener noreferrer';
  title.append(el('span', html.caption || html.path || 'HTML miniapp'), open);
  frame.src = 'about:blank';
  host.append(title, frame);
  htmlUrl(sessionId, html.path).then(url => { frame.src = url; open.href = url; })
    .catch(error => { frame.replaceWith(el('p', `HTML unavailable: ${error.message}`, 'muted')); });
  return host;
}

function renderTranscript() {
  const transcript = $('#transcript'); const session = current();
  const list = (events.get(selected) || []).filter(record => ['operation_started', 'runtime', 'diagram_finished', 'operation_finished', 'session_interrupted', 'session_continued'].includes(record.kind));
  const key = `${selected}:${list.at(-1)?.seq}:${details}:${session?.operation?.id}:${session?.state}:${Boolean(spec)}`;
  if (key === transcriptKey) return; transcriptKey = key;
  const atBottom = transcript.scrollTop + transcript.clientHeight >= transcript.scrollHeight - 60;
  const nodes = [],downloaded=new Set(); let streaming; let streamText = ''; let lastStream;
  let reasoningBlock; let reasoningText = '';
  const flushReasoning = () => {
    if (reasoningBlock) reasoningBlock.querySelector('.reasoning-size').textContent = `${reasoningText.length.toLocaleString()} chars`;
    reasoningBlock = undefined; reasoningText = '';
  };
  const flush = () => {
    flushReasoning();
    if (streaming) { streaming.replaceChildren(markdown(streamText)); lastStream = streamText; }
    streaming = undefined; streamText = ''; toolRow = undefined;
  };
  const toolCalls = collectToolCalls(list);
  let toolRow;
  const openTools = toolOpen;
  const addTool = call => {
    if (!toolRow) { toolRow = el('div', undefined, 'tool-row'); nodes.push(toolRow); }
    toolRow.append(toolBadge(call));
    if (call.state === 'running') startToolTimer();
  };
  for (const record of list) {
    if (record.kind === 'operation_started') {
      flush(); lastStream = undefined;
      const op = record.payload;
      if (op.kind === 'chat') {
        const node = el('article', undefined, 'message user');
        node.append(el('div', 'You', 'message-label'), el('div', op.text, 'bubble'));
        if (op.attachments?.length) {
          node.append(attachmentChips(op.attachments));
          for (const file of op.attachments) if (file.mimeType && /^(image|video)\//.test(file.mimeType)) {
            node.append(mediaFigure(record.sessionId || selected, { path: file.path, mimeType: file.mimeType, caption: file.name }, { compact: true }));
          }
        }
        nodes.push(node);
      }
      else { const node = el('div', undefined, 'operation-card'); const title = el('div', undefined, 'operation-title'); title.append(icon('play'), el('span', op.kind === 'workflow' ? op.name : op.kind === 'inbox' ? 'Background delivery' : 'Resume suspension')); node.append(title); if (op.inputs && Object.keys(op.inputs).length) node.append(el('pre', JSON.stringify(op.inputs, null, 2))); nodes.push(node); }
    } else if (record.kind === 'runtime') {
      const event = record.payload;
      if (event.type === 'stream') {
        if (!streaming) { const node = el('article', undefined, 'message assistant'); const heading = el('div', 'DeepClause', 'message-label'); heading.prepend(icon('chat')); streaming = el('div'); node.append(heading, streaming); nodes.push(node); }
        streamText += event.content || ''; continue;
      }
      if (event.type === 'agent_message' && event.agentMessage) {
        flush(); const message = event.agentMessage;
        const node = el('article', undefined, 'message background');
        node.append(el('div', `Background message · ${message.sender?.name || 'subagent'}`, 'message-label'), markdown(message.text)); nodes.push(node);
      }
      else if (event.type === 'agent_inbox') { /* Status is rendered beside the controls. */ }
      else if (event.type === 'media') { flush(); nodes.push(mediaFigure(record.sessionId || selected, event.media ?? event)); }
      else if (event.type === 'html') { flush(); nodes.push(htmlBlock(record.sessionId || selected, event.html ?? event)); }
      else if (event.type === 'download' && event.download) { const key=JSON.stringify([record.operationId || record.seq,event.download.path]);if(downloaded.has(key))continue;downloaded.add(key);flush();nodes.push(fileRibbon(event.download)); }
      else if (event.type === 'workflow_result') { flush(); nodes.push(workflowResult(event.workflow)); }
      else if (['answer', 'output'].includes(event.type)) { flush(); if (event.content && !(event.type === 'answer' && event.content === lastStream)) nodes.push(assistantMessage(event.content, event.type === 'output' ? 'Output' : 'DeepClause')); lastStream = undefined; }
      else if (event.type === 'error') { flush(); nodes.push(el('div', event.content || 'Execution failed.', 'message error')); }
      else if (event.type === 'reasoning') {
        if (!reasoningBlock) {
          const block = el('details', undefined, 'reasoning-block message'); block.open = true;
          const summary = el('summary'); summary.append(icon('chat'), el('span', 'Reasoning'), el('span', '0 chars', 'reasoning-size'));
          const body = el('div', undefined, 'reasoning-text');
          block.append(summary, body); nodes.push(block); reasoningBlock = block; reasoningText = '';
        }
        reasoningBlock.querySelector('.reasoning-text').textContent = reasoningText += event.content || '';
        continue;
      } else if (event.type === 'tool_call') {
        // One pill per call: the start event renders it, the completion updates it.
        const call = toolCalls.byStart.get(record.seq);
        if (call) { if (streaming) { streaming.replaceChildren(markdown(streamText)); streaming = undefined; streamText = ''; } flushReasoning(); addTool(call); }
        continue;
      } else if (details && !['form', 'usage'].includes(event.type)) { flush(); nodes.push(el('div', `${event.type}: ${event.content || event.toolSummary || event.toolName || event.taskDescription || ''}`, 'technical')); }
    } else if (record.kind === 'diagram_finished') { flush(); nodes.push(button(`View diagram: ${record.payload.entry}`, () => showDiagram(record.payload), 'diagram', 'btn small')); }
    else if (record.kind === 'operation_finished') { flush(); nodes.push(el('div', `Operation ${record.payload.status}`, `operation-note ${record.payload.status}`)); }
    else if (record.kind === 'session_continued') { flush(); nodes.push(el('div', record.payload.notice, 'operation-note continued')); }
    else if (record.kind === 'session_interrupted') { flush(); nodes.push(el('div', record.payload.reason, 'message error')); }
  }
  flush();
  if (![...document.querySelectorAll('[data-tool-elapsed]')].length) stopToolTimer();
  if (!nodes.length) {
    const welcome = el('div', undefined, 'work-welcome');
    welcome.append(el('div', undefined, 'welcome-mark'),el('h2','DeepClause Harness'),markdown(session?.mode==='develop' ? 'Describe what this workflow should do in chat, or edit the code alongside it. Review Changes, generate a diagram, test explicitly, and inspect or restore revisions in History.' : session?.summary || spec?.shell.welcome || 'Create an Agent or choose a workflow to get started.'));nodes.push(welcome);
  }
  if (session?.operation) { const busy = el('div', undefined, 'thinking-indicator'); busy.append(el('span', undefined, 'spinner'), document.createTextNode('Working…')); nodes.push(busy); }
  transcript.replaceChildren(...nodes);
  transcript.dataset.session = selected || '';
  if (restoreScroll) { transcript.scrollTop = scrollPositions.get(selected) ?? transcript.scrollHeight; restoreScroll = false; }
  else if (atBottom) transcript.scrollTop = transcript.scrollHeight;
  markBackgroundRead();
}
function workflowFieldControl(field, initial = field.default) {
  const required = field.required ?? field.default === undefined;
  const control = fieldControl({...field,required,allowEmpty:field.type==='string',widget:field.type==='string' ? 'textarea' : undefined},initial);
  return {...control,value:()=>{const value=control.value();return value===null && !required ? undefined : value;}};
}
function fieldControl(field, initial) {
  let input;
  if (field.type === 'null') {
    input = el('input'); input.value = 'null'; input.disabled = true;
  } else if (field.enum) {
    input = el('select'); input.append(el('option', 'Choose…'));
    for (const value of field.enum) { const option = el('option', field.options?.find(option => option.value === value)?.title || value); option.value = value; input.append(option); }
    input.value = initial ?? '';
  } else if (field.type==='file' || field.widget==='file') {
    input=el('input'); input.value=initial ?? ''; input.placeholder='workspace/relative/path';
    const label=el('label',undefined,'field'); label.append(el('span',`${field.title || field.name}${field.required ? ' *' : ''} (file)`),input);
    const actions=el('div',undefined,'file-input-actions');
    actions.append(button('Choose from workspace',async()=>{const path=await browseFiles(true,input.value);if(path) {input.value=path;input.dispatchEvent(new Event('input',{bubbles:true}));}},'folder','btn small'));
    const upload=el('input');upload.type='file';upload.hidden=true;
    const uploadButton=button('Upload file',()=>upload.click(),'plus','btn small');
    upload.onchange=async()=>{const file=upload.files?.[0];if(!file)return;uploadButton.disabled=true;try{const result=await uploadFile(file);input.value=result.path;input.dispatchEvent(new Event('input',{bubbles:true}));}catch(error){showError(error);}finally{uploadButton.disabled=false;upload.value='';}};
    actions.append(uploadButton,upload);if(spec?.capabilities.workspaceFiles)label.append(actions);input.required=Boolean(field.required);
    if(field.description)label.append(el('small',field.description));
    return {node:label,value:()=>input.value};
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
  if (field.required && field.type !== 'boolean' && !field.allowEmpty) input.required = true;
  const label = el('label', undefined, 'field'); label.append(el('span', `${field.title || field.name}${field.required ? ' *' : ''} (${field.type})`), input);
  if (field.description) label.append(el('small', field.description));
  return { node: label, value: () => field.type === 'null' ? null : field.type === 'boolean' ? input.checked : ['integer', 'number'].includes(field.type) ? (input.value === '' ? null : Number(input.value)) : field.type === 'array' ? JSON.parse(input.value) : input.value };
}
const formDrafts = new Map();
function renderInteractions() {
  const root = $('#interactions'); const session = current();
  const signature = JSON.stringify([selected, session?.inputs, session?.forms, session?.inbox, session?.state]);
  if (root.dataset.signature === signature) return;
  root.dataset.signature = signature;
  const nodes = [];
  if (session?.inbox && session.state === 'ready') {
    const status = session.inbox;
    const panel = el('div', undefined, 'operation-note inbox-status');
    panel.append(el('span', `Background inbox: ${status.pending} queued${status.paused ? ` · ${status.paused}` : ''} `),
      button(status.paused ? 'Resume background' : 'Pause background', () => api(`sessions/${session.id}/inbox`, {action:status.paused ? 'resume' : 'pause'}).then(refresh), undefined, 'btn small'));
    nodes.push(panel);
  }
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
    announcedProcesses.add(process.processId); if (innerWidth > 960) toggleDock(true,'processes');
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
  const toolCalls = collectToolCalls(list);
  let toolRow;
  const openTools = toolOpen;
  const addTool = call => {
    if (!toolRow) { toolRow = el('div', undefined, 'tool-row'); nodes.push(toolRow); }
    toolRow.append(toolBadge(call));
    if (call.state === 'running') startToolTimer();
  };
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
function readyForAuthor(session) {return session?.state==='ready' && !session.operation && session.mode==='develop';}
async function downloadFile(file) {
  try {
    const response=await fetch('/api/files/content?path='+encodeURIComponent(file.path),{headers:{Authorization:'Bearer '+token}});
    if(!response.ok){const result=await response.json();throw new Error(result.error || 'Download failed');}
    const object=URL.createObjectURL(await response.blob());
    const link=el('a');link.href=object;link.download=file.name || file.path.split('/').at(-1) || 'download';document.body.append(link);link.click();link.remove();setTimeout(()=>URL.revokeObjectURL(object),60000);
  } catch(error){showError(error);}
}

async function uploadFile(file) {
  if(file.size>25*1024*1024)throw new Error('Upload limit is 25 MiB');
  const form=new FormData();form.append('file',file);
  const response=await fetch('/api/files/uploads',{method:'POST',headers:{Authorization:'Bearer '+token},body:form});
  const result=await response.json();if(!response.ok)throw new Error(result.error || 'Upload failed');return result;
}
function browseFiles(pick=false,initial='') {
  return new Promise(resolve=>{
    const dialog=el('dialog',undefined,'modal file-browser wide');
    const heading=el('div',undefined,'modal-header');heading.append(el('h2',pick ? 'Choose a workspace file' : 'Workspace files'),button('',()=>dialog.close(),'close','btn ghost icon-only'));
    heading.querySelector('button').setAttribute('aria-label','Close file browser');
    const body=el('div',undefined,'modal-body'),error=el('p',undefined,'error');error.setAttribute('role','alert');
    dialog.append(heading,error,body);document.body.append(dialog);dialog.onclose=()=>{resolve(undefined);dialog.remove();};
    let generation=0;
    const load=async(path='',offset=0)=>{
      const own=++generation;
      try {
        const result=await api(`files?path=${encodeURIComponent(path)}&offset=${offset}`);if(own!==generation || !dialog.open)return;
        error.textContent='';const toolbar=el('div',undefined,'file-browser-toolbar');
        toolbar.append(button('Workspace',()=>load(''),'folder','btn small'),el('code',result.path || '/'));
        if(result.path)toolbar.append(button('Up',()=>load(result.path.split('/').slice(0,-1).join('/')),undefined,'btn small'));
        const search=el('input');search.placeholder='Filter this page';search.setAttribute('aria-label','Filter files');toolbar.append(search);
        const list=el('div',undefined,'file-browser-list'),preview=el('div',undefined,'file-preview');
        const draw=()=>list.replaceChildren(...result.entries.filter(item=>item.name.toLowerCase().includes(search.value.toLowerCase())).map(item=>{
          const row=el('div',undefined,'file-browser-row');
          row.append(button(item.name,async()=>{
            if(item.directory){await load(item.path);return;}
            if(pick){resolve(item.path);dialog.close();return;}
            const own=++generation;const data=await api('files/preview?path='+encodeURIComponent(item.path));if(own!==generation || !dialog.open)return;
            preview.replaceChildren(fileRibbon({...item,size:data.size}),el('pre',data.text===null ? 'Binary file — download to inspect.' : data.text),...(data.truncated ? [el('p','Preview truncated at 64 KiB.','muted')] : []));
          },item.directory ? 'folder' : 'file','btn ghost file-browser-name'));
          if(!item.directory && !pick)row.append(fileRibbon(item,'Download'));return row;
        }));
        search.oninput=draw;draw();
        body.replaceChildren(toolbar,list);
        if(result.next!==undefined)body.append(button('Next 200',()=>load(path,result.next),undefined,'btn small'));
        if(offset)body.append(button('First page',()=>load(path),undefined,'btn small'));
        body.append(preview);if(!result.entries.length)list.append(el('p','No visible files in this directory.','muted'));
      }catch(problem){error.textContent=String(problem.message || problem);}
    };
    dialog.showModal();void load(initial.includes('/') ? initial.split('/').slice(0,-1).join('/') : '');
  });
}
function modal(title, content, wide = false) {
  delete $('#modal').dataset.appSession;$('#modal').dataset.ownerSession=selected || '';
  $('#modal-title').textContent = title; $('#modal-content').replaceChildren(content); $('#modal').classList.toggle('wide', wide); $('#modal-error').hidden = true;
  if (!$('#modal').open) $('#modal').showModal();
}
async function withAuthorLoading(action) {
  const dialog=el('dialog',undefined,'modal author-loading');dialog.setAttribute('aria-label','Opening workflow author');dialog.setAttribute('aria-busy','true');
  const status=el('div',undefined,'author-loading-status');status.setAttribute('role','status');
  const spinner=el('span',undefined,'spinner');spinner.setAttribute('aria-hidden','true');status.append(spinner,el('h2','Opening workflow author…'));
  dialog.append(status,el('p','Preparing the runtime and conversation. This can take a few seconds.','muted'));
  dialog.addEventListener('cancel',event=>event.preventDefault());
  dialog.addEventListener('keydown',event=>{if(event.key==='Escape'){event.preventDefault();event.stopPropagation();}});
  document.body.append(dialog);dialog.showModal();
  try { return await action(); } finally { dialog.close();dialog.remove(); }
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
  filter.oninput = draw; draw(); root.append(list); modal(processId ? 'Process execution trace' : 'Agent/run execution trace', root, true);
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
  if(typeof entry==='string')entry={goal:entry};
  const sessionId = selected;
  const result = await api('diagrams', { entry:entry.goal,...(entry.draftSessionId ? {draftSessionId:entry.draftSessionId} : {}),...(entry.workflowId ? {workflowId:entry.workflowId,revision:entry.revision} : {}), ...(sessionId ? { sessionId } : {}) });
  if (result.cached) { await showDiagram(result.diagram); return; }
  diagramJob = { id: result.operationId, sessionId };
  const root = el('div'); root.append(el('p', 'Generating a model-assisted diagram…'), button('Cancel generation', () => api(`diagrams/jobs/${result.operationId}/cancel`, {})));
  modal('Diagram', root);
}
function editAgentDialog(agent){
  return new Promise(resolve=>{
    const dialog=el('dialog',undefined,'modal agent-editor');const heading=el('div',undefined,'modal-header');
    const close=button('',()=>dialog.close(),'close','btn ghost icon-only');close.setAttribute('aria-label','Close Agent settings');heading.append(el('h2',agent ? 'Agent settings' : 'Create Agent'),close);
    const form=el('form',undefined,'modal-body'),error=el('p',undefined,'error');error.setAttribute('role','alert');
    const title=el('input');title.value=agent?.title || '';title.required=true;title.maxLength=120;title.setAttribute('aria-label','Agent name');
    const label=el('label','Name','field');label.append(title);form.append(label);
    const instructions=el('textarea');instructions.rows=6;instructions.value=agent?.additionalSystemPrompt || '';instructions.setAttribute('aria-label','Additional system prompt');
    const work=agent?.mode!=='develop',managed=spec?.capabilities.agentManagement;
    if(managed && work){const field=el('label','Additional system prompt','field');field.append(instructions,el('small','Appended to the original harness instructions. Does not grant tools, network access or approvals.'));form.append(field);instructions.disabled=Boolean(agent?.operation || agent?.suspended);}
    const use=el('input');use.type='checkbox';use.checked=agent?.allowMessages===true;use.setAttribute('aria-label','Allow incoming messages');
    if(spec?.capabilities.agentMessagePermissions && work){const field=el('label',undefined,'recipient-choice');field.append(use,document.createTextNode('Allow incoming messages'));form.append(field,el('p','Allows explicitly addressed Agent/workflow messages. Multiple Agents can be enabled independently. Turning this off blocks new deliveries; it does not discard already accepted messages. Saved Agents must be reopened before delivery.','muted'));}
    const save=el('button',agent ? 'Save Agent' : 'Create Agent','btn primary');save.type='submit';form.append(error,save);
    form.onsubmit=async event=>{
      event.preventDefault();if(save.disabled)return;save.disabled=true;
      try{
        const body={title:title.value,...(managed && work ? {additionalSystemPrompt:instructions.value,...(spec?.capabilities.agentMessagePermissions ? {allowMessages:use.checked} : {})} : {})};
        const result=await api(agent ? `sessions/${agent.id}` : 'sessions',body,agent ? 'PATCH' : 'POST');
        await refresh();resolve(result);dialog.close();
      }catch(failure){error.textContent=String(failure.message || failure);}finally{save.disabled=false;}
    };
    dialog.dataset.ownerSession=agent?.id || '';dialog.append(heading,form);document.body.append(dialog);dialog.onclose=()=>{resolve(undefined);dialog.remove();};dialog.showModal();title.focus();
  });
}
function workflow(entry,test=false) {
  const owner=selected;
  const form=el('form',undefined,'workflow-form');
  form.append(el('p',test ? 'Run the draft with the server’s configured host tools and network policy. Commands, messages and workflow calls have real effects. Source edits stay in the draft directory; file inputs are copied, and draft-local downloads stay local.' : `Run this exact workflow${entry.version ? ` version ${entry.version}` : ''}. New commits do not change an already-open run form.`,'muted'));
  const controls=entry.inputs.map(field=>workflowFieldControl(field));
  for(const control of controls)form.append(control.node);
  const scheduling=el('section',undefined,'schedule-controls');scheduling.hidden=true;
  const mode=el('select');for(const [value,title] of [['interval','Every N seconds'],['cron','Cron (5 fields)'],['once','Once (ISO timestamp)']]){const option=el('option',title);option.value=value;mode.append(option);}
  const when=el('input');when.value='3600';when.setAttribute('aria-label','Schedule expression');
  const timezone=el('input');timezone.value=Intl.DateTimeFormat().resolvedOptions().timeZone || 'UTC';timezone.setAttribute('aria-label','IANA timezone');
  const limit=el('input');limit.type='number';limit.min='1';limit.max='10000';limit.value='10';limit.setAttribute('aria-label','Maximum scheduled runs');
  mode.onchange=()=>{when.value=mode.value==='cron' ? '0 9 * * *' : mode.value==='once' ? new Date(Date.now()+3600000).toISOString() : '3600';timezone.hidden=mode.value!=='cron';};timezone.hidden=true;
  scheduling.append(el('p','Explicit approval: enable this schedule. Versions are pinned; no overlap, automatic retries or catch-up. Restored schedules are paused.','muted'),el('label','Timing'),mode,when,timezone,el('label','Maximum runs'),limit);
  form.append(scheduling);
  const run=el('button',test ? 'Test draft' : 'Run workflow','btn primary');run.type='submit';form.append(run);
  if(!test && spec?.capabilities.workflowAuthoring)form.append(button('Schedule instead',()=>{scheduling.hidden=!scheduling.hidden;run.textContent=scheduling.hidden ? 'Run workflow' : 'Enable schedule';},'clock','btn'));
  form.onsubmit=async event=>{
    event.preventDefault();if(run.disabled)return;run.disabled=true;
    try{
      const inputs=Object.fromEntries(entry.inputs.map((field,index)=>[field.name,controls[index].value()]));
      const body={inputs,...(spec?.capabilities.workflowAuthoring ? {workflowId:entry.workflowId,revision:entry.revision} : {})};
      if(test){await api(`sessions/${owner}/test`,{name:entry.name,inputs});$('#modal').close();await refresh();}
      else if(!scheduling.hidden){const time=mode.value==='cron' ? {cron:when.value,timezone:timezone.value} : mode.value==='once' ? {at:when.value} : {everySeconds:Number(when.value)};await api('schedules',{...body,name:entry.name,when:time,maxRuns:Number(limit.value),enabled:true});await showSchedules();}
      else{const result=await api(`workflows/${encodeURIComponent(entry.name)}/runs`,body);$('#modal').close();sessions.push(result.session);await refresh();await openRun(result.sessionId);}
    }catch(error){showError(error);}finally{run.disabled=false;}
  };
  modal((test ? 'Test · ' : '')+entry.name,form);
}
async function loadWorkflows(){
  workflowEntries=spec?.capabilities.workflowAuthoring ? (await api('workflows')).entries : spec.shell.workflows;renderWorkflowTree();
}
function renderWorkflowTree(){
  if(!spec)return;
  const authorByWorkflow=new Map();for(const author of sessions.filter(item=>item.mode==='develop' && item.authoring).sort((a,b)=>(b.authoring.version ?? 0)-(a.authoring.version ?? 0) || a.createdAt.localeCompare(b.createdAt)))if(!authorByWorkflow.has(author.authoring.workflowId))authorByWorkflow.set(author.authoring.workflowId,author);
  const authors=[...authorByWorkflow.values()],entries=[...workflowEntries];
  for(const author of authors)if(!entries.some(entry=>entry.workflowId===author.authoring.workflowId) && !entries.some(entry=>!entry.workflowId && entry.name===author.authoring.deploymentName))entries.push({workflowId:author.authoring.workflowId,name:author.title.replace(/^Author · /,''),inputs:[],draft:true});
  $('#workflows').replaceChildren(...entries.map(entry=>{
    const key=entry.workflowId ? 'id:'+entry.workflowId : 'base:'+entry.name;
    const children=authors.filter(item=>entry.workflowId ? item.authoring.workflowId===entry.workflowId : item.authoring.deploymentName===entry.name && !workflowEntries.some(e=>e.workflowId===item.authoring.workflowId));
    const group=el('section',undefined,'workflow-group'),node=el('div',undefined,'entry work-side-row');group.dataset.workflowKey=key;group.classList.toggle('active',children.some(author=>author.id===selected));
    const run=button('',()=>workflow(entry),undefined,'work-side-item');run.disabled=Boolean(entry.draft);run.append(...sidebarItem(entry.name,entry.draft ? 'Unpublished draft' : `${entry.version ? `v${entry.version} · ` : ''}${entry.inputs.map(input=>`${input.name}: ${input.type}`).join(' · ') || 'No inputs'}`,'play'));node.append(run);
    const diagram=button('',()=>entry.draft ? diagramFor({...entry,goal:undefined,draftSessionId:children[0]?.id}) : diagramFor(entry),'diagram','btn ghost icon-only');diagram.title='Workflow diagram';diagram.setAttribute('aria-label',diagram.title);diagram.disabled=Boolean(entry.draft || (entry.workflowId && !spec?.capabilities.workflowDiagrams));node.append(diagram);
    const edit=button('',()=>withAuthorLoading(async()=>{const agent=entry.draft ? children[0].state==='ready' ? children[0] : await api(`sessions/${children[0].id}/continue`,{}) : entry.workflowId ? await api(`workflows/${entry.workflowId}/edit`,{}) : await api('workflows/from-deployment',{name:entry.name});await refresh();await loadWorkflows();await selectSession(agent.id);}),'edit','btn ghost icon-only');edit.title=entry.workflowId ? 'Edit workflow with an Agent' : 'Edit a copy of bundled workflow';edit.setAttribute('aria-label',edit.title);edit.disabled=entry.editable===false || (entry.workflowId ? !spec?.capabilities.workflowAuthoring : !spec?.capabilities.deploymentWorkflowEditing);if(entry.editable===false)edit.title='Separate workflow.dml provenance is required; the full harness will not be copied';node.append(edit);
    if(spec?.capabilities.workflowManagement){const remove=button('',async()=>{if(!confirm(`Delete workflow '${entry.name}' and its author sessions? Future schedules are disabled. Existing runs retain their pinned results/code. This cannot be undone.`))return;await api(entry.workflowId ? `workflows/${entry.workflowId}` : `workflows/deployment/${encodeURIComponent(entry.name)}`,undefined,'DELETE');await refresh();await loadWorkflows();},'trash','btn ghost danger icon-only');remove.title='Delete workflow';remove.setAttribute('aria-label',remove.title);node.append(remove);}group.append(node);
    edit.setAttribute('aria-current',String(children.some(author=>author.id===selected)));return group;
  }));
  $('#workflow-count').textContent=entries.length;
  if(!entries.length)$('#workflows').append(el('p','Create a workflow with an Agent','work-side-empty'));
}
async function showSchedules(){
  const result=await api('schedules');const root=el('div');root.append(el('p','Runs are pinned to the selected revision. A host restart restores definitions paused, without replay.','muted'));
  for(const schedule of result.schedules){
    const row=el('section',undefined,'schedule-row');row.append(el('h3',schedule.name),el('p',`${schedule.enabled ? 'Enabled' : 'Paused'} · ${schedule.runs}/${schedule.maxRuns} runs · ${JSON.stringify(schedule.when)}`),el('p',schedule.next ? 'Next: '+new Date(schedule.next).toLocaleString() : 'No next occurrence'));
    if(schedule.last){row.append(el('p',`Last: ${schedule.last.status}${schedule.last.error ? ' · '+schedule.last.error : ''}`));if(schedule.last.runId)row.append(button('View run',async()=>{ $('#modal').close();await selectSession(schedule.last.runId);},'play','btn small'));}
    const latest=workflowEntries.find(entry=>entry.workflowId===schedule.workflowId && entry.name===schedule.name);
    if(latest && latest.revision!==schedule.revision){const update=button(`Update to v${latest.version}`,()=>reviseSchedule(schedule,latest),'edit','btn small');update.disabled=schedule.enabled || Boolean(schedule.running);update.title='Pause and finish the current run before updating';row.append(update);}
    row.append(button(schedule.enabled ? 'Pause' : 'Resume',async()=>{await api(`schedules/${schedule.id}`,{enabled:!schedule.enabled},'PATCH');await showSchedules();},'clock','btn small'),button('Delete',async()=>{if(confirm('Delete this schedule?')){await api(`schedules/${schedule.id}`,undefined,'DELETE');await showSchedules();}},'trash','btn small'));
    root.append(row);
  }
  if(!result.schedules.length)root.append(el('p','No schedules yet. Choose a workflow, then Schedule instead.'));modal('Schedules',root,true);
}
function reviseSchedule(schedule,entry){
  const form=el('form');form.append(el('p',`Review inputs for v${entry.version}. Saving changes future runs only and leaves the schedule paused; the existing run budget is retained.`));
  const controls=entry.inputs.map(field=>workflowFieldControl(field,schedule.inputs[field.name]));for(const control of controls)form.append(control.node);
  form.append(el('button','Save scheduled revision','btn primary'));
  form.onsubmit=async event=>{event.preventDefault();try{const inputs=Object.fromEntries(entry.inputs.map((field,index)=>[field.name,controls[index].value()]));await api(`schedules/${schedule.id}`,{name:entry.name,revision:entry.revision,inputs},'PATCH');await showSchedules();}catch(error){showError(error);}};
  modal('Update schedule',form);
}
async function showSource(expectedRoot){
  if(spec?.capabilities.authoringWorkspace){const pane=$('#author-workspace');if(innerWidth<=960)pane.classList.toggle('show-code');$('#source').replaceChildren(icon('edit'),document.createTextNode(pane.classList.contains('show-code') ? 'Conversation' : 'Code'));await authorPanel.load(current(),true);if(innerWidth>960)$('#author-code .source-editor')?.focus();return;}

  const id=selected;const state=await api(`sessions/${id}/source`);const root=el('div');
  root.append(el('p',`Develop harness version ${state.spec.version ?? 0}. Save validates and commits a new version; successful activation updates the catalog immediately. Tests have separate effect isolation.`,'muted'));
  const source=el('textarea',undefined,'source-editor');source.value=state.source;source.spellcheck=false;source.setAttribute('aria-label','Workflow DML source');root.append(source);
  const save=button('Validate, commit & activate',async()=>{
    if(save.disabled)return;save.disabled=true;
    try{const result=await api(`sessions/${id}/source`,{source:source.value,expectedHash:state.spec.hash},'PUT');if(result.error)throw new Error(result.error);await refresh();await loadWorkflows();if(root.isConnected && $('#modal').open)await showSource(root);}
    finally{save.disabled=false;}
  },'edit','btn primary');root.append(save);
  const workflowId=current()?.authoring?.workflowId;
  if(workflowId && current()?.authoring?.baseRevision){
    const history=await api(`workflows/${workflowId}/versions`);const versions=el('div',undefined,'version-list');
    for(const item of history.versions)versions.append(button(`Inspect published v${item.version}`,async()=>{
      const version=await api(`workflows/${workflowId}/versions/${item.revision}`);const view=el('div');view.append(el('p',`Published v${version.version} · immutable revision ${version.revision}`,'muted'),el('h3','DML source'),el('pre',version.source),el('h3','Linked files'),versionFilesSection({api,el,button,workflowId,revision:version.revision,assets:version.assets}),button('Back to editor',showSource,undefined,'btn'));modal('Published workflow version',view,true);
    },undefined,'btn small'));root.append(el('h3','Published versions'),versions);
  }
  if(selected!==id || (expectedRoot && (!expectedRoot.isConnected || !$('#modal').open)))return;
  modal('Workflow code & versions',root,true);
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
  const session=current();
  if(session?.mode==='develop') {
    root.append(el('h3','Workflow authoring capability scopes'),el('p',session.state==='ready' ? 'Author-model tools and DML execution are separate scopes; draft execution inherits the server’s real host capabilities. Discussing a plan never grants absent capabilities.' : 'Recorded capabilities from the last runtime; reopen the author to refresh them.','muted'));
    root.append(session.capabilityReport ? markdown(session.capabilityReport) : el('p','This server does not provide a scoped capability report. Deployment tools are not draft permissions. Upgrade/restart for the new report.'));
    modal('Workflow authoring capabilities',root);return;
  }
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
  const names = new Set([...(spec.capabilities.tools || []), ...(spec.shell.hostTools || []).filter(name => name !== 'execute'),...(spec.capabilities.workspaceFiles ? ['download_file'] : []),...(spec.capabilities.agentInbox ? ['agent_send'] : [])]);
  capabilities.replaceChildren(...[...names].map(name => {
    const available = spec.capabilities.tools.includes(name) || ['show_image','download_file','agent_send'].includes(name);
    const node = el('div', undefined, 'host-capability' + (available ? '' : ' unavailable'));
    const copy = el('div'); copy.append(el('strong', name), el('small', !available ? 'Disabled by the host (--no-tools)' : name==='download_file' ? 'Read-only authenticated file presentation' : name==='agent_send' ? 'Explicitly addressed Agents · Allow incoming messages must be enabled' : spec.shell.hostTools?.includes(name) ? 'Assistant + DML' : 'Available to DML'));
    node.append(icon('terminal'), copy); return node;
  }));
  if (!names.size) capabilities.append(el('p', 'Host tools disabled', 'muted'));
  root.append(capabilities, el('p', spec.capabilities.sandbox ? 'Host commands use the configured sandbox.' : 'Trusted shared workspace — not a security sandbox. The network flag is not a host firewall.', 'muted'));
  if(session?.capabilityReport)root.append(el('h3',session.state==='ready' ? 'Current DML runtime report' : 'Recorded DML runtime report'),markdown(session.capabilityReport));
  modal('Harness info', root);
}
async function boot() {
  let authMessage;
  for (;;) {
    if (!token) await requestToken(authMessage);
    try { spec = await api('harness'); break; }
    catch (error) { if (error.status !== 401) throw error; token = ''; authMessage = 'That token is no longer valid. Use the token from the current server startup URL.'; }
  }
  document.title = 'DeepClause Harness';
  if (!spec.persistenceAvailable || spec.diagnostics.length) showError([...spec.diagnostics, ...(!spec.persistenceAvailable ? ['Event persistence unavailable.'] : [])].join('\n'));
  // Older running servers may still serve freshly built UI files: feature-detect
  // before importing new assets or requesting endpoints that they do not own.
  $('#files').hidden=!spec.capabilities.workspaceFiles;$('#schedules').hidden=!spec.capabilities.workflowAuthoring;$('#create-workflow').hidden=!spec.capabilities.workflowAuthoring;
  if(spec.capabilities.workspaceFiles){const files=await import('/files.js');fileRibbon=files.fileRibbon;files.configureDownloads(downloadFile);configureFileRenderer(fileRibbon);}
  await loadWorkflows();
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
$('#transcript').addEventListener('scroll', markBackgroundRead, {passive:true});
document.addEventListener('visibilitychange', markBackgroundRead);
$('#new-session').onclick=async()=>{try{const agent=await editAgentDialog();if(agent)await selectSession(agent.id);}catch(error){showError(error);}};
$('#delete-agent').onclick=async()=>{
  const agent=current();if(!agent || !confirm(`Permanently delete '${agent.title}'? This stops its work and deletes its conversation, inbox, traces and private draft/history. Published workflows and workspace files remain. This cannot be undone.`))return;
  try{await api(`sessions/${agent.id}?purge=true`,undefined,'DELETE');accept({seq:0,kind:'session_deleted',payload:{id:agent.id}});await refresh();if(selected)await selectSession(selected);}catch(error){showError(error);}
};
$('#info').onclick = showInfo;
$('#files').onclick=()=>browseFiles().catch(showError);
$('#schedules').onclick=()=>showSchedules().catch(showError);
$('#create-workflow').onclick=()=>{
  const form=el('form');const name=el('input');name.required=true;name.placeholder='Workflow name';name.setAttribute('aria-label','Workflow name');const id=el('input');id.required=true;id.pattern='[a-z][a-z0-9_]{0,63}';id.placeholder='workflow_id';id.setAttribute('aria-label','Workflow ID');
  name.oninput=()=>{if(!id.dataset.edited)id.value=name.value.toLowerCase().replace(/[^a-z0-9]+/g,'_').replace(/^[^a-z]+/,'').slice(0,64);};id.oninput=()=>{id.dataset.edited='true';};
  form.append(el('p','Start a Develop Agent to author and test DML. A successful commit activates it immediately. The initial draft is an echo template, not a generated solution.','muted'),name,id,el('button','Create authoring Agent','btn primary'));
  form.onsubmit=async event=>{event.preventDefault();const submit=form.querySelector('button');if(submit.disabled)return;submit.disabled=true;try{await withAuthorLoading(async()=>{const agent=await api('workflows',{id:id.value,name:name.value});$('#modal').close();await refresh();await selectSession(agent.id);});}catch(error){showError(error);}finally{submit.disabled=false;}};
  modal('Create workflow',form);name.focus();
};
$('#source').onclick=()=>showSource().catch(showError);
$('#workflow-settings').onclick=()=>authorPanel.settings().catch(showError);
$('#test-workflow').onclick=async()=>{try{const state=await api(`sessions/${selected}/source`);const entries=state.spec.shell?.workflows || [];if(entries.length===1)workflow(entries[0],true);else{const root=el('div');for(const entry of entries)root.append(button(entry.name,()=>workflow(entry,true),'play'));modal('Choose draft workflow',root);}}catch(error){showError(error);}};
$('#new-agent-from-history').onclick = () => $('#new-session').click();
$('#details').onclick = () => { details = !details; $('#details').replaceChildren(icon('details'), document.createTextNode(details ? 'Hide details' : 'Details')); $('#details').setAttribute('aria-pressed', String(details)); renderTranscript(); renderLogs(); };
async function showApps() {
  const session = current(); if (!session || session.state !== 'ready') return;
  const result = await api(`sessions/${session.id}/previews`);
  if (current()?.id !== session.id) return;
  const root = el('div'); root.append(el('p', 'Local HTTP apps in this session’s VM. Start the app on 0.0.0.0, then publish its port. Closing publication does not stop the guest server. No WebSockets or public hosting.'));
  const form = el('form', undefined, 'app-port-form'), input = el('input');
  input.type = 'number'; input.min = '1024'; input.max = '65535'; input.value = '3000'; input.required = true; input.setAttribute('aria-label', 'VM app port');
  const publish = el('button', 'Publish VM port', 'btn'); publish.type = 'submit'; form.append(input, publish);
  form.onsubmit = event => { event.preventDefault(); publish.disabled = true; void api(`sessions/${session.id}/previews`, {port:Number(input.value)}).then(()=>{if(current()?.id===session.id && $('#modal').open) return showApps();}).catch(showError).finally(()=>{publish.disabled=false;}); }; root.append(form);
  const frameArea = el('div', undefined, 'app-frame-area');
  for (const app of result.previews) {
    const row = el('div', undefined, 'app-preview-row'); row.append(el('strong', `VM port ${app.port}`));
    row.append(button('Open preview', async () => {
      const launch = await api(`sessions/${session.id}/previews/${app.port}/launch`, {});
      if (current()?.id !== session.id || !$('#modal').open) return;
      const url = new URL(launch.url);
      if (url.protocol !== 'http:' || url.hostname !== location.hostname || url.origin === location.origin) throw new Error('Invalid preview origin');
      const iframe = el('iframe'); iframe.title = `VM app on port ${app.port}`; iframe.className = 'app-preview-frame';
      iframe.sandbox = 'allow-scripts allow-same-origin allow-forms'; iframe.referrerPolicy = 'no-referrer'; iframe.src = url.href;
      frameArea.replaceChildren(el('p', `Isolated app origin: ${url.origin}`), iframe);
    }));
    row.append(button('Close publication', async () => { await api(`sessions/${session.id}/previews/${app.port}`,undefined,'DELETE'); if(current()?.id===session.id && $('#modal').open) await showApps(); })); root.append(row);
  }
  root.append(frameArea); modal('Apps · ' + session.title, root, true); $('#modal').dataset.appSession = session.id;
}
$('#apps').onclick = () => showApps().catch(showError);
$('#modal').addEventListener('close', () => {
  if ($('#modal').dataset.appSession) { $('#modal-content').replaceChildren(); delete $('#modal').dataset.appSession; }
});
$('#trace').onclick = () => showTrace().catch(showError);
$('#rename').onclick = () => {
  if(spec?.capabilities.agentManagement){void editAgentDialog(current()).catch(showError);return;}
  const sessionId = selected; const form = el('form'); const field = el('label', 'Agent name', 'field'); const input = el('input'); input.value = current()?.title || ''; input.required = true; input.maxLength = 120; field.append(input); form.append(field, el('button', 'Save name', 'btn primary'));
  form.onsubmit = event => { event.preventDefault(); void api(`sessions/${sessionId}`, { title: input.value }, 'PATCH').then(() => { $('#modal').close(); return refresh(); }).catch(showError); };
  modal('Rename Agent', form); input.select();
};
$('#close-session').onclick = () => { if (confirm('Close this Agent/run and stop ALL its processes?')) void api(`sessions/${selected}`, undefined, 'DELETE').then(refresh).catch(showError); };
$('#stop').onclick = () => api(`sessions/${selected}/cancel`, { operationId: current()?.operation?.id }).then(refresh).catch(showError);
$('#resume').onclick = () => api(`sessions/${selected}/operations`, { kind: 'resume' }).then(refresh).catch(showError);
$('#modal-close').onclick = () => $('#modal').close();
$('#modal').addEventListener('cancel', event => { if ($('#modal-close').hidden) event.preventDefault(); });
$('#modal').addEventListener('close', () => { if (currentImage) { URL.revokeObjectURL(currentImage); currentImage = undefined; } });
$('#dismiss-warning').onclick = () => { $('#warning-bar').hidden = true; $('#warning').textContent = ''; };
$('#sidebar-toggle').onclick = () => toggleNav(); $('#process-toggle').onclick = () => toggleDock(dockTab==='processes' ? !dockOpen : true,'processes'); $('#dock-close').onclick = () => toggleDock(false);
$('#runs-toggle').onclick=()=>toggleDock(dockTab==='runs' ? !dockOpen : true,'runs');$('#dock-process-tab').onclick=()=>toggleDock(true,'processes');$('#dock-runs-tab').onclick=()=>toggleDock(true,'runs');$('#run-filter').onchange=()=>{runKey='';renderRuns();};
$('#pane-backdrop').onclick = () => { toggleNav(false); toggleDock(false); };
window.addEventListener('resize', syncPanels);
document.addEventListener('keydown', event => { if (event.key === 'Escape' && !$('#modal').open) { toggleNav(false); toggleDock(false); } });
$('#message').oninput = () => { drafts.set(selected, $('#message').value); $('#message').style.height = 'auto'; $('#message').style.height = Math.min($('#message').scrollHeight, 180) + 'px'; };
$('#message').onkeydown = event => { if (event.key === 'Enter' && !event.shiftKey && !event.isComposing) { event.preventDefault(); if (!$('#chat button').disabled && $('#message').value.trim()) $('#chat').requestSubmit(); } };
$('#attach').onclick = () => $('#attach-input').click();
$('#attach-input').onchange = async () => {
  const input = $('#attach-input');
  const files = [...(input.files ?? [])];
  window.__attachFiles = files.length;
  input.value = '';
  for (const file of files) {
    if (pendingAttachments.length >= MAX_ATTACHMENTS) { showError(new Error(`At most ${MAX_ATTACHMENTS} attachments`)); break; }
    try {
      $('#attach').disabled = true;
      const uploaded = await uploadFile(file);
      pendingAttachments.push({ path: uploaded.path, name: uploaded.name || file.name, size: uploaded.size ?? file.size,
        ...(/^(image|video)\//.test(file.type) ? { mimeType: file.type } : {}) });
      renderPendingAttachments();
    } catch (error) { showError(error); }
    finally { $('#attach').disabled = false; }
  }
};
$('#chat').onsubmit = async event => {
  event.preventDefault(); if (sending || !canMessage(current()) || current()?.operation || current()?.suspended) return;
  const sessionId = selected; const text = $('#message').value; if (!text.trim()) return;
  const attachments = pendingAttachments.length ? pendingAttachments.map(({ path, name, size }) => ({ path, name, size })) : undefined;
  sending = true; render();
  try {
    const start=()=>api(`sessions/${sessionId}/operations`, { kind: 'chat', text, ...(attachments ? { attachments } : {}) });
    await (current()?.mode==='develop' && canReopen(current()) ? withAuthorLoading(start) : start());drafts.delete(sessionId);
    if (selected === sessionId && $('#message').value === text) { $('#message').value = ''; $('#message').style.height = 'auto'; }
    pendingAttachments.splice(0); renderPendingAttachments();
    await refresh();
  } catch (error) { showError(error); } finally { sending = false; render(); }
};
// Periodically refresh badges and persistence warnings even without foreground events.
setInterval(() => { if (spec) { void refresh().catch(() => {}); void api('harness').then(info => { if (!info.persistenceAvailable) showError('Event persistence unavailable; execution continues.'); }).catch(() => {}); } }, 5000);
void boot().catch(showError);
