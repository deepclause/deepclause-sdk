import {lineDiff} from '/diff.js';

/**
 * Read-only linked files of one immutable published revision. The host serves
 * bounded text previews (64 KiB) for each declared asset, so an author can see
 * exactly what a run would have available without touching the draft.
 */
export function versionFilesSection({api,el,button,workflowId,revision,assets}){
  const root=el('section',undefined,'version-files');root.setAttribute('aria-label','Linked files in this published version');
  if(!assets?.length){root.append(el('p','No linked files in this version.','muted'));return root;}
  for(const asset of assets){
    const row=el('div',undefined,'version-file'),body=el('pre',undefined,'version-file-preview');body.hidden=true;
    const toggle=button(`${asset.path} · ${asset.size} B`,async()=>{
      if(!body.hidden){body.hidden=true;return;}
      if(!body.dataset.loaded){try{const file=await api(`workflows/${workflowId}/versions/${revision}/asset?path=${encodeURIComponent(asset.path)}`);body.textContent=file.text===null?'Binary file; text preview unavailable.':file.text+(file.truncated?'\n\n… preview limited to 64 KiB':'');body.dataset.loaded='true';}catch(error){body.textContent=`Could not load ${asset.path}: ${error.message}`;}}
      body.hidden=false;
    },undefined,'btn small');
    toggle.setAttribute('aria-expanded','false');
    toggle.addEventListener('click',()=>toggle.setAttribute('aria-expanded',String(!body.hidden)));
    row.append(toggle,el('small',`sha256 ${String(asset.sha256).slice(0,12)} · read-only`,'muted'),body);root.append(row);
  }
  return root;
}

export function createAuthoringPanel({api,el,button,current,modal,showError,onRefresh,onSelect,onDiagram,withAuthorLoading=action=>action()}){
  const root=document.querySelector('#author-code'),cache=new Map();let active,ui,generation=0;
  function diffNode(before,after){
    const rows=lineDiff(before,after),changed=rows.filter(row=>row.kind!=='context'),box=el('div',undefined,'source-diff');box.setAttribute('aria-label','Workflow source diff');
    box.append(el('p',`${changed.filter(r=>r.kind==='add').length} added · ${changed.filter(r=>r.kind==='remove').length} removed`,'diff-summary'));
    if(!changed.length)box.append(el('p','No code changes.','muted'));
    let shown=0;
    for(let i=0;i<rows.length;i++){if(rows[i].kind==='context' && !rows.slice(Math.max(0,i-2),i+3).some(row=>row.kind!=='context'))continue;if(shown++>=1200){box.append(el('p','Diff display limited to 1,200 lines. Full source remains in Code.'));break;}const line=el('pre',(rows[i].kind==='add' ? '+ ' : rows[i].kind==='remove' ? '- ' : '  ')+rows[i].text,'diff-line '+rows[i].kind);box.append(line);}
    return box;
  }
  function paint(){
    const item=cache.get(active);if(!item || !ui)return;
    const session=current(),busy=Boolean(session?.operation)||session?.state!=='ready';
    ui.status.textContent=item.conflict ? 'Agent updated the code. Your local edits are preserved; load latest before saving.' : item.dirty ? 'Unsaved local edits' : `Draft ${item.state?.spec.version ?? 0}${session?.authoring?.version ? ` · Published v${session.authoring.version}` : ''}${busy ? ' · Agent working' : ' · In sync'}`;
    ui.save.disabled=busy || !item.dirty || item.conflict || item.saving;
    ui.latest.hidden=!item.conflict;ui.history.disabled=!item.state;
    ui.diagram.replaceChildren(...(item.state?.spec.shell?.workflows ?? []).map(entry=>{const b=button(entry.name,()=>onDiagram(entry,active),'diagram','btn ghost small');b.disabled=busy || item.dirty || item.state?.spec.status!=='ready';return b;}));
    ui.diff.replaceChildren(diffNode(item.dirty ? item.state?.source ?? '' : item.previous ?? item.buffer,item.buffer));
    ui.codeTab.setAttribute('aria-pressed',String(!item.diff));ui.diffTab.setAttribute('aria-pressed',String(Boolean(item.diff)));ui.editor.hidden=Boolean(item.diff);ui.diff.hidden=!item.diff;
  }
  function build(id){
    active=id;root.replaceChildren();const toolbar=el('div',undefined,'author-toolbar');
    const codeTab=button('Code',()=>{cache.get(id).diff=false;paint();},undefined,'btn ghost small'),diffTab=button('Changes',()=>{cache.get(id).diff=true;paint();},undefined,'btn ghost small');
    const history=button('History',showHistory,'clock','btn ghost small');const refresh=button('Refresh',()=>load(current(),true),'info','btn ghost small');toolbar.append(codeTab,diffTab,history,refresh);
    const status=el('p','Loading workflow code…','source-status'),editor=el('textarea',undefined,'source-editor');editor.spellcheck=false;editor.disabled=true;editor.setAttribute('aria-label','Workflow DML source');
    editor.oninput=()=>{const item=cache.get(id);item.buffer=editor.value;item.dirty=item.buffer!==item.state?.source;paint();};
    const diff=el('div',undefined,'author-diff-scroll'),diagram=el('div',undefined,'author-diagrams');diagram.setAttribute('aria-label','Draft workflow diagrams');
    const save=button('Validate, commit & activate',async()=>{const item=cache.get(id);if(save.disabled)return;item.saving=true;paint();try{const result=await api(`sessions/${id}/source`,{source:item.buffer,expectedHash:item.baseHash},'PUT');if(result.error)throw new Error(result.error);item.dirty=false;item.conflict=false;await onRefresh();await load(current(),true);}finally{item.saving=false;paint();}},'edit','btn primary small');
    save.disabled=true;history.disabled=true;
    const latest=button('Load latest code',()=>{const item=cache.get(id);if(item.dirty && !confirm('Discard your unsaved local edits and load the Agent’s latest code?'))return;item.dirty=false;item.conflict=false;item.buffer=item.state.source;item.baseHash=item.state.spec.hash;editor.value=item.buffer;paint();},undefined,'btn small');latest.hidden=true;
    const actions=el('div',undefined,'author-save');actions.append(save,latest);root.append(toolbar,status,diagram,editor,diff,actions);ui={status,editor,diff,diagram,save,latest,history,codeTab,diffTab};
  }
  async function load(session,force=false){
    if(!session || session.mode!=='develop'){root.hidden=true;active=undefined;generation++;return;}
    root.hidden=false;let item=cache.get(session.id);if(!item){item={buffer:'',dirty:false};cache.set(session.id,item);if(cache.size>24)cache.delete(cache.keys().next().value);}
    if(active!==session.id){build(session.id);ui.editor.value=item.buffer;force=true;}
    if(item.actorHash!==session.hash)force=true;
    if(session.state!=='ready'){ui.status.textContent='Saved author session. Send a message to reopen before editing code.';ui.editor.disabled=true;ui.save.disabled=true;return;}
    ui.editor.disabled=!item.state;if(item.loading){item.again ||= force;paint();return;}
    if(item.state && !force){paint();return;}
    item.loading=true;const turn=++generation,id=session.id;
    try{const state=await api(`sessions/${id}/source`);if(turn!==generation || active!==id)return;
      if(item.state?.source!==state.source || item.state?.spec.hash!==state.spec.hash){item.previous=item.state?.source ?? state.source;if(item.dirty){item.conflict=true;}else{item.buffer=state.source;item.baseHash=state.spec.hash;ui.editor.value=state.source;}}
      item.state=state;item.actorHash=session.hash;ui.editor.disabled=false;paint();
    }catch(error){if(active===id)ui.status.textContent=error.message;}finally{item.loading=false;if(item.again && active===id){item.again=false;void load(current(),true);}}
  }
  async function showHistory(){
    const session=current();if(!session?.authoring)return;const owner=session.id;
    const body=el('div');body.append(el('p','Published history. Restore updates code in this same author conversation and creates a new validated revision. Conversation history is retained; active runs and external effects are not rewound.','muted'));
    const entries=(await api('workflows')).entries,head=entries.find(entry=>entry.workflowId===session.authoring.workflowId);
    if(!head)body.append(el('p','This draft has not been published yet. Commit a valid change to create its first published version.'));
    else{const history=await api(`workflows/${head.workflowId}/versions`);for(const version of history.versions){const row=el('section',undefined,'author-history-row');row.append(el('h3',`v${version.version}${version.revision===head.revision ? ' · Current' : ''}`),el('small',new Date(version.createdAt).toLocaleString()));
      row.append(button('Inspect / diff',async()=>{const saved=await api(`workflows/${head.workflowId}/versions/${version.revision}`),view=el('div');if(active!==owner || !cache.has(owner))return;view.append(el('h3',`Published v${saved.version}`),diffNode(saved.source,cache.get(active)?.state?.source ?? ''),el('pre',saved.source,'history-source'),el('h3','Linked files'),versionFilesSection({api,el,button,workflowId:head.workflowId,revision:saved.revision,assets:saved.assets}),button('Back to history',showHistory));modal('Workflow history',view,true);document.querySelector('#modal').dataset.ownerSession=owner;},'edit','btn small'));
      const restore=button('Restore this version',async()=>{if(!confirm(`Restore published v${version.version} into this workflow's author session? This replaces current draft code and linked assets, discards unsaved local code edits, and publishes a new revision. Conversation history is kept. External effects are not undone.`))return;await withAuthorLoading(async()=>{const author=await api(`workflows/${head.workflowId}/restore`,{revision:version.revision,expectedRevision:head.revision});const item=cache.get(owner);if(item){item.dirty=false;item.conflict=false;}document.querySelector('#modal').close();await onRefresh();await onSelect(author.id);});},'clock','btn small');restore.disabled=version.revision===head.revision || Boolean(session.operation);row.append(restore);body.append(row);}}
    if(active!==owner || !cache.has(owner))return;
    modal('Workflow history',body,true);document.querySelector('#modal').dataset.ownerSession=session.id;
  }
  async function settings(){
    const session=current();if(!session?.authoring || session.state!=='ready' || session.operation)throw new Error('Finish the current workflow turn before changing settings');
    if(cache.get(session.id)?.dirty)throw new Error('Save or discard local code edits before changing workflow settings');
    const state=await api(`sessions/${session.id}/source`);if(active!==session.id)return;const entry=state.spec.shell?.workflows[0];if(!entry)throw new Error('Declare a valid workflow interface before editing its settings');
    const form=el('form',undefined,'workflow-settings-form'),field=el('label','Workflow name','field'),input=el('input');input.value=entry.name;input.required=true;input.maxLength=120;input.setAttribute('aria-label','Workflow name');field.append(input);form.append(field,el('p','Saving commits the validated workflow interface. The workflow ID and its author conversation stay the same.','muted'));
    const save=el('button','Save workflow settings','btn primary');save.type='submit';form.append(save);
    form.onsubmit=async event=>{event.preventDefault();if(save.disabled)return;save.disabled=true;try{await api(`sessions/${session.id}/workflow-settings`,{name:input.value.trim(),previousName:entry.name,expectedHash:state.spec.hash},'PATCH');document.querySelector('#modal').close();await onRefresh();await load(current(),true);}catch(error){showError(error);}finally{save.disabled=false;}};
    modal('Workflow settings',form);document.querySelector('#modal').dataset.ownerSession=session.id;input.focus();
  }
  return {load,history:showHistory,settings,forget(id){cache.delete(id);if(active===id){active=undefined;generation++;root.replaceChildren();root.hidden=true;}}};
}
