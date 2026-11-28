import { describe, expect, it } from 'vitest'
import { createWorkAgentTools, type HarnessToolController } from '../src/repl/harness-tools.js'
import type { ShellSpec } from '../src/types.js'

const shell: ShellSpec = {
  kind: 'agent',
  system: 'You are a test assistant.',
  hostTools: ['show_image'],
  tools: [
    {
      name: 'lookup_order',
      goal: 'lookup_order',
      description: 'Find an order.',
      inputs: [{ name: 'OrderId', type: 'string' }],
      outputs: [{ name: 'Order', type: 'string' }],
    },
  ],
  workflows: [
    {
      name: 'Review',
      goal: 'review',
      inputs: [{ name: 'Text', type: 'string' }],
      outputs: [{ name: 'Summary', type: 'string' }],
    },
  ],
  welcome: '',
}

function controller(): HarnessToolController {
  return {
    shell: () => shell,
    isFrozen: () => false,
    execute: async () => ({
      bindings: [{ name: 'Out1', value: 'result' }],
      solutions: [[{ name: 'Out1', value: 'result' }]],
      output: '',
      elapsedMs: 1,
    }),
    executeForeground: async () => ({
      bindings: [{ name: 'Out1', value: 'result' }],
      solutions: [[{ name: 'Out1', value: 'result' }]],
      output: '',
      elapsedMs: 1,
    }),
    showImage: async () => ({ message: 'image' }),
  } as unknown as HarnessToolController
}

describe('Work agent tools', () => {
  it('exposes declared tools and run_workflow, never authoring/DML tools', () => {
    const tools = createWorkAgentTools(controller())
    expect([...tools.keys()].sort()).toEqual(['lookup_order', 'run_workflow', 'show_image'])
    expect(tools.has('execute')).toBe(false)
    expect(tools.has('reference')).toBe(false)
    expect(tools.has('define')).toBe(false)
  })

  it('deduplicates names when the host pins a bundled workflow and invokes its pinned host runner',async()=>{
    let called=false;
    const tools=createWorkAgentTools(controller(),undefined,null,{entries:[shell.workflows[0]],run:async()=>{called=true;return {ok:true,status:'succeeded',outputs:{Report:'pinned'},output:'',elapsedMs:0};}});
    expect((tools.get('run_workflow')!.parameters.properties?.name as {enum:string[]}).enum).toEqual(['Review']);
    expect(await tools.get('run_workflow')!.execute({name:'Review',inputs:{Text:'hello'}})).toMatchObject({ok:true,outputs:{Report:'pinned'}});expect(called).toBe(true);
  });

  it('removes deleted bundled workflows from schemas and rejects a stale name at invocation',async()=>{
    const empty={entries:[],disabledLocal:['Review'],run:async()=>{throw new Error('must not run');}};
    expect(createWorkAgentTools(controller(),undefined,null,empty).has('run_workflow')).toBe(false);
    const tools=createWorkAgentTools(controller(),undefined,null,{...empty,entries:[{...shell.workflows[0],name:'Live'}]});
    expect(JSON.stringify(tools.get('run_workflow')!.parameters)).not.toContain('Review');
    expect(await tools.get('run_workflow')!.execute({name:'Review',inputs:{Text:'no'}})).toMatchObject({ok:false,error:'unknown workflow: Review'});
  });

  it('exposes bash only when declared AND registered, preserving the original policy wrapper and signal', async () => {
    const host = controller(); host.shell = () => ({ ...shell, hostTools: ['bash'] });
    const signal = new AbortController().signal;
    const bash = { description: 'Policy-wrapped bash', parameters: { type: 'object' }, execute: async (_args: unknown, context?: { signal?: AbortSignal }) => { expect(context?.signal).toBe(signal); return 'approved'; } };
    const tools = createWorkAgentTools(host, new Map([['bash', bash]]));
    expect(tools.get('bash')?.description).toBe(bash.description);
    expect(await tools.get('bash')!.execute({ command: 'pwd' }, { signal })).toBe('approved');
    expect(createWorkAgentTools(host).has('bash')).toBe(false);
    expect(createWorkAgentTools(controller(), new Map([['bash', bash]])).has('bash')).toBe(false);
    expect(tools.has('execute')).toBe(false);
    expect(createWorkAgentTools(host, new Map([['bash', bash]]), { mode: 'blacklist', tools: ['bash'] }).has('bash')).toBe(false);
    const policy = { mode: 'whitelist' as const, tools: ['bash'] };
    const revocable = createWorkAgentTools(host, new Map([['bash', bash]]), policy);
    policy.tools.length = 0;
    await expect(revocable.get('bash')!.execute({ command: 'pwd' }, { signal })).rejects.toThrow('whitelist');
  });

  it('requires host registration and preserves revocable download presentation policy',async()=>{
    const signal=new AbortController().signal;
    const download={description:'Policy-wrapped download',parameters:{type:'object'},execute:async(_args:unknown,context?:{signal?:AbortSignal})=>{expect(context?.signal).toBe(signal);return 'presented';}};
    const registered=new Map([['download_file',download]]),policy={mode:'whitelist' as const,tools:['download_file']};
    expect(createWorkAgentTools(controller()).has('download_file')).toBe(false);
    expect(createWorkAgentTools(controller(),registered,{mode:'blacklist',tools:['download_file']}).has('download_file')).toBe(false);
    const tools=createWorkAgentTools(controller(),registered,policy);
    expect(await tools.get('download_file')!.execute({path:'report.txt'},{signal})).toBe('presented');
    policy.tools.length=0;await expect(tools.get('download_file')!.execute({path:'report.txt'},{signal})).rejects.toThrow('whitelist');
  });

  it('calls a declared tool with typed inputs and returns named outputs', async () => {
    const tools = createWorkAgentTools(controller())
    const result = await tools.get('lookup_order')!.execute({ OrderId: 'A-1' })
    expect(result).toMatchObject({ ok: true, outputs: { Order: 'result' } })
  })

  it('runs a workflow with input values', async () => {
    const tools = createWorkAgentTools(controller())
    const result = await tools.get('run_workflow')!.execute({ name: 'Review', inputs: { Text: 'hi' } })
    expect(result).toMatchObject({ ok: true, outputs: { Summary: 'result' } })
  })
})
