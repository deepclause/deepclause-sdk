import { afterEach, describe, expect, it } from 'vitest';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';
import { createHarnessRepl, type HarnessRepl, type HarnessReplOptions } from '../src/repl/index.js';

const resources: Array<() => Promise<void>> = [];
const backend = { complete: async () => { throw new Error('No model calls expected'); } };
afterEach(async () => { for (const close of resources.splice(0).reverse()) await close(); });

async function workspace(): Promise<string> {
  const root = await fs.mkdtemp(path.join(os.tmpdir(), 'dc-source-order-'));
  resources.push(() => fs.rm(root, { recursive: true, force: true }));
  return root;
}
async function open(root: string, options: Partial<HarnessReplOptions> = {}): Promise<HarnessRepl> {
  const repl = await createHarnessRepl({ workspacePath: root, harness: 'source_order',
    autoLoadHarness: false, history: { dir: '.pi/deepclause/repl' }, backend, ...options });
  resources.push(() => repl.dispose());
  return repl;
}
async function succeeds(repl: HarnessRepl, goal: string): Promise<void> {
  const events = [];
  for await (const event of repl.query(goal)) events.push(event);
  expect(events.filter(event => event.type === 'error')).toEqual([]);
  expect(events.some(event => event.type === 'solution')).toBe(true);
}

const clauses = `
ordered("first").
singleton("only").
ordered("second").
ordered("second").
ordered("third").
choice("first") :- !.
choice("fallback").
`;
const orderedGoal = 'findall(X,ordered(X),Xs),Xs == ["first","second","second","third"],once(choice(C)),C == "first",singleton("only").';

describe('loadable source preserves Prolog clause order', () => {
  it('keeps interleaved clauses, duplicates, and cuts stable over repeated editor round-trips', async () => {
    const repl = await open(await workspace());
    expect((await repl.session.loadCode(clauses)).error).toBeUndefined();
    await succeeds(repl, orderedGoal);
    const source = await repl.session.harnessSource();
    expect(source.indexOf('choice("first")')).toBeLessThan(source.indexOf('choice("fallback")'));
    for (let round = 0; round < 3; round++) {
      expect((await repl.session.replaceHarness(await repl.session.harnessSource())).error).toBeUndefined();
      await succeeds(repl, orderedGoal);
      expect(await repl.session.harnessSource()).toBe(source);
    }
  });

  it('preserves definition and append order, including named variables', async () => {
    const repl = await open(await workspace());
    await repl.session.beginTurn();
    expect((await repl.session.define('choose/2',
      'choose(Value,Result) :- Value == "special", !, Result = "specific".\nchoose(Value,Value).')).ok).toBe(true);
    expect((await repl.session.assertMany('item("one"). item("two").')).ok).toBe(true);
    await repl.session.endTurn();
    expect((await repl.session.loadCode('item("three"). item("four").')).error).toBeUndefined();
    const source = await repl.session.harnessSource();
    expect(source).toContain('choose(Value,Result)');
    expect((await repl.session.replaceHarness(source)).error).toBeUndefined();
    await succeeds(repl, 'once(choose("special",Result)),Result == "specific",findall(X,item(X),Items),Items == ["one","two","three","four"].');
  });

  it('keeps executable Work snapshots and saved-session resumes in the same order', async () => {
    const root = await workspace(), author = await open(root);
    expect((await author.session.loadCode(`
workflow(_{name:"Choose",goal:"choice",inputs:[],outputs:[_{name:"Result",type:"string"}]}).
choice("first") :- !.
choice("fallback").
`)).error).toBeUndefined();
    const spec = await author.workSpec();
    expect(spec.status).toBe('ready');
    let work = await open(root, { mode: 'work', harnessSnapshot: spec.snapshot });
    const id = work.session.getSessionId();
    for (let round = 0; round < 3; round++) {
      const events = [];
      for await (const event of work.runWorkflow('Choose', {})) events.push(event);
      expect(events.filter(event => event.type === 'error')).toEqual([]);
      const result = events.find(event => 'workflow' in event && event.workflow)?.workflow?.result;
      expect(result).toMatchObject({ status: 'succeeded', outputs: { Result: 'first' } });
      await work.dispose();
      if (round < 2) work = await open(root, { mode: 'work', sessionId: id, resume: true });
    }
  });
});
