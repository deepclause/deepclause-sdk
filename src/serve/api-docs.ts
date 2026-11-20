import type { ShellSpec, ShellWorkflow } from '../types.js';
import { workToolParameters } from '../work/index.js';

interface Deployment { harness: string; hash: string; model: string; provider: string; shell: Pick<ShellSpec, 'kind' | 'workflows' | 'tools' | 'welcome' | 'hostTools'> }
const quote = (text: string) => `'${text.replace(/'/g, `'"'"'`)}'`;
export function buildApiDocumentation(deployment: Deployment, origin: string) {
  const curl = (method: string, path: string, body?: unknown) => `curl ${method === 'GET' ? '' : `-X ${method} `}"$BASE_URL${path}" \\\n  -H "Authorization: Bearer $DC_SERVE_TOKEN"${body === undefined ? '' : ` \\\n  -H 'Content-Type: application/json' \\\n  --data ${quote(JSON.stringify(body))}`}`;
  const sections = [
    { title: 'Inspect this harness', method: 'GET', path: '/api/harness', description: 'Public Work contract, selected model, supported capabilities and persistence health.', curl: curl('GET', '/api/harness') },
    { title: 'List conversations and workflow runs', method: 'GET', path: '/api/sessions', description: 'Each item has kind agent or workflow. Workflow runs have their workflow name and result status.', curl: curl('GET', '/api/sessions') },
    ...(deployment.shell.kind === 'agent' ? [
      { title: 'New agent conversation', method: 'POST', path: '/api/sessions', description: 'Creates an agent conversation, never a workflow run. Save the returned id as SESSION_ID.', curl: curl('POST', '/api/sessions', {}) },
      { title: 'Ask the agent', method: 'POST', path: '/api/sessions/{id}/operations', description: 'Returns 202 and an operationId. Sending to a compatible saved agent first reopens its memory automatically. File/name labels may differ if the program hash matches. Follow the event feed for actual results.', curl: curl('POST', '/api/sessions/$SESSION_ID/operations', { kind: 'chat', text: 'Help me with this harness.' }) },
      { title: 'Continue a saved agent conversation', method: 'POST', path: '/api/sessions/{id}/continue', description: 'Optional explicit reopen without sending a message; normal chat sends already reopen compatible saved agents. Restores memory under current host policy, preserving the original SDK history namespace. Old processes, forms and suspended continuations are not restarted. A different program hash is rejected.', curl: curl('POST', '/api/sessions/$SESSION_ID/continue', {}) },
    ] : []),
    ...deployment.shell.workflows.map((flow: ShellWorkflow) => {
      const inputs = Object.fromEntries(flow.inputs.map(input => [input.name, input.type === 'boolean' ? true : ['integer', 'number'].includes(input.type) ? 1 : input.type === 'file' ? 'input.txt' : 'example']));
      const path = `/api/workflows/${encodeURIComponent(flow.name)}/runs`;
      return { title: `Run workflow: ${flow.name}`, method: 'POST', path, description: `Creates a separate workflow execution session. Inputs: ${flow.inputs.map(input => `${input.name}: ${input.type}`).join(', ') || 'none'}. Outputs: ${flow.outputs.map(output => `${output.name}: ${output.type}`).join(', ') || 'none'}. No assistant decision or title-model call is made.`, curl: curl('POST', path, { inputs }) };
    }),
    { title: 'Resume a live suspended execution', method: 'POST', path: '/api/sessions/{id}/operations', description: 'Resumes an actual live DML suspension. This is different from continuing a saved agent conversation. Old suspended continuations do not survive server restart.', curl: curl('POST', '/api/sessions/$SESSION_ID/operations', { kind: 'resume' }) },
    { title: 'Inspect session and pending input', method: 'GET', path: '/api/sessions/{id}', description: 'Includes kind, workflow status/result/outputs, operation, pending input/forms, process state and usage.', curl: curl('GET', '/api/sessions/$SESSION_ID') },
    { title: 'Stream all session events', method: 'GET', path: '/api/events', description: 'SSE sequence IDs support reconnect with ?after=N. Disconnecting does not cancel execution.', curl: curl('GET', '/api/events').replace('curl ', 'curl -N ') },
    { title: 'Cancel foreground operation', method: 'POST', path: '/api/sessions/{id}/cancel', description: 'Use the operationId returned when starting it. Hard fallback can interrupt this session and its processes.', curl: curl('POST', '/api/sessions/$SESSION_ID/cancel', { operationId: 'replace-with-operation-id' }) },
    { title: 'Reply to pending input', method: 'POST', path: '/api/sessions/{id}/inputs/{inputId}', description: 'Read the pending id from the session. An empty body cancels that input.', curl: curl('POST', '/api/sessions/$SESSION_ID/inputs/$INPUT_ID', { answer: 'My answer' }) },
    { title: 'Submit a form', method: 'POST', path: '/api/sessions/{id}/forms/{formId}', description: 'Use the current revision, named action and values from the session form contract. Stale revisions are rejected.', curl: curl('POST', '/api/sessions/$SESSION_ID/forms/$FORM_ID', { revision: 1, action: 'submit', values: {} }) },
    { title: 'List managed processes', method: 'GET', path: '/api/sessions/{id}/processes', description: 'Processes belong to one session; no generic launch/restart endpoint is exposed.', curl: curl('GET', '/api/sessions/$SESSION_ID/processes') },
    { title: 'Read saved process logs', method: 'GET', path: '/api/sessions/{id}/processes/{processId}/logs', description: 'Paged journal events; use ?after=N for subsequent pages.', curl: curl('GET', '/api/sessions/$SESSION_ID/processes/$PROCESS_ID/logs') },
    { title: 'Stop a managed process', method: 'POST', path: '/api/sessions/{id}/processes/{processId}/stop', description: 'Explicit stop; linked processes or hard-preempted siblings may also stop.', curl: curl('POST', '/api/sessions/$SESSION_ID/processes/$PROCESS_ID/stop', {}) },
    { title: 'Session trace', method: 'GET', path: '/api/sessions/{id}/trace', description: 'Actual captured execution trace; partial/truncated/unavailable are stated explicitly.', curl: curl('GET', '/api/sessions/$SESSION_ID/trace') },
    { title: 'Process trace', method: 'GET', path: '/api/sessions/{id}/processes/{processId}/trace', description: 'Actual retained process trace.', curl: curl('GET', '/api/sessions/$SESSION_ID/processes/$PROCESS_ID/trace') },
    ...([...deployment.shell.workflows, ...deployment.shell.tools].slice(0, 1).map(entry => ({ title: 'Generate a deployment diagram', method: 'POST', path: '/api/diagrams', description: 'Explicit model call for a declared entry of the current pinned deployment. No live session is required. Optional sessionId attributes usage to a live/saved conversation. Returns a job or cached artifact reference.', curl: curl('POST', '/api/diagrams', { entry: entry.goal, mode: 'presentation' }) }))),
    { title: 'Cancel diagram generation', method: 'POST', path: '/api/diagrams/jobs/{jobId}/cancel', description: 'Use the operationId returned by diagram generation as JOB_ID.', curl: curl('POST', '/api/diagrams/jobs/$JOB_ID/cancel', {}) },
    { title: 'Read a diagram artifact', method: 'GET', path: '/api/diagrams/{artifactId}', description: 'SVG/Mermaid artifact referenced by diagram_finished events.', curl: curl('GET', '/api/diagrams/$ARTIFACT_ID') },
    { title: 'Read event history', method: 'GET', path: '/api/events/history', description: 'Bounded JSONL history page; optional sessionId/processId and after cursor.', curl: curl('GET', '/api/events/history?sessionId=$SESSION_ID&after=0&limit=500') },
    { title: 'Close a session', method: 'DELETE', path: '/api/sessions/{id}', description: 'Stops all managed work in the session. Its history remains available; agent conversations can be explicitly continued later.', curl: curl('DELETE', '/api/sessions/$SESSION_ID') },
  ];
  const operationSchema = { oneOf: [...(deployment.shell.kind === 'agent' ? [{ type: 'object', properties: { kind: { const: 'chat' }, text: { type: 'string' } }, required: ['kind', 'text'] }] : []), { type: 'object', properties: { kind: { const: 'resume' } }, required: ['kind'] }] };
  const paths: Record<string, Record<string, unknown>> = {};
  for (const section of sections) {
    const parameters = [...section.path.matchAll(/\{(\w+)\}/g)].map(match => ({ name: match[1], in: 'path', required: true, schema: { type: 'string' } }));
    paths[section.path] ??= {};
    paths[section.path][section.method.toLowerCase()] = { summary: section.title, description: section.description, ...(parameters.length ? { parameters } : {}), responses: { [section.method === 'POST' && (section.path.endsWith('/operations') || section.path.endsWith('/runs')) ? '202' : section.path === '/api/sessions' && section.method === 'POST' ? '201' : '200']: { description: 'Accepted/result; inspect workflow_result for success.' }, '401': { description: 'Invalid bearer token' }, '409': { description: 'Session state or revision conflict' } } };
  }
  const requestBody = (schema: unknown) => ({ required: true, content: { 'application/json': { schema } } });
  if (deployment.shell.kind === 'agent') {
    (paths['/api/sessions'].post as Record<string, unknown>).requestBody = requestBody({ type: 'object', properties: { title: { type: 'string' } } });
  }
  (paths['/api/sessions/{id}/operations'].post as Record<string, unknown>).requestBody = requestBody(operationSchema);
  for (const flow of deployment.shell.workflows) (paths[`/api/workflows/${encodeURIComponent(flow.name)}/runs`].post as Record<string, unknown>).requestBody = requestBody({ type: 'object', properties: { inputs: workToolParameters(flow) }, required: ['inputs'], additionalProperties: false });
  for (const section of sections) if (section.method === 'POST' && !(paths[section.path].post as Record<string, unknown>).requestBody) (paths[section.path].post as Record<string, unknown>).requestBody = requestBody({ type: 'object' });
  return {
    deployment: { harness: deployment.harness, hash: deployment.hash, model: deployment.model, provider: deployment.provider, shellKind: deployment.shell.kind },
    setup: `export BASE_URL=${quote(origin)}\nexport DC_SERVE_TOKEN='paste-the-server-bearer-token-here'\n# Use actual IDs returned by the API:\nexport SESSION_ID='s_...'`,
    notice: 'Trusted shared workspace, not tenant isolation. Never automatically retry operations: side effects may already have happened. The token below is a placeholder, not a model API key.',
    sections,
    openapi: { openapi: '3.1.0', info: { title: `${deployment.harness} — DeepClause Work API`, version: '1.0.0' }, servers: [{ url: origin }], security: [{ bearerAuth: [] }], components: { securitySchemes: { bearerAuth: { type: 'http', scheme: 'bearer' } } }, paths },
  };
}
