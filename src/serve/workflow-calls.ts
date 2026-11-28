import type { WorkflowCallScope } from './sessions.js';

export const WORKFLOW_CALL_DEPTH = 4;
export const WORKFLOW_CALL_BUDGET = 16;

/** Shared root-operation budget, but a separate immutable ancestry for each child. */
export function descendWorkflowCall(scope: WorkflowCallScope, key: string): WorkflowCallScope {
  if (++scope.budget.calls > WORKFLOW_CALL_BUDGET) throw new Error(`Workflow call budget exhausted (${WORKFLOW_CALL_BUDGET})`);
  if (scope.ancestors.includes(key)) throw new Error('Recursive workflow call refused');
  if (scope.ancestors.length >= WORKFLOW_CALL_DEPTH) throw new Error(`Workflow call depth limit reached (${WORKFLOW_CALL_DEPTH})`);
  return {budget:scope.budget,ancestors:[...scope.ancestors,key]};
}
