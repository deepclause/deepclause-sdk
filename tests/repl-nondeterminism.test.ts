/**
 * `end_turn` advisory probe: committed pure predicates that yield many solutions
 * on fresh variables are flagged as probably nondeterministic. Side-effecting and
 * fact-table predicates are skipped.
 */
import { afterEach, beforeEach, describe, expect, it } from 'vitest';
import * as fs from 'fs/promises';
import * as os from 'os';
import * as path from 'path';
import { execFile } from 'node:child_process';
import { promisify } from 'node:util';
import { fileURLToPath } from 'node:url';

import { createHarnessRepl, type HarnessRepl } from '../src/repl/index.js';

let workspace: string;
let repl: HarnessRepl;

beforeEach(async () => {
  workspace = await fs.mkdtemp(path.join(os.tmpdir(), 'deepclause-nondet-'));
  repl = await createHarnessRepl({ workspacePath: workspace, model: 'test-model', provider: 'openai' });
});

afterEach(async () => {
  await repl.dispose();
  await fs.rm(workspace, { recursive: true, force: true });
});

async function commit(clauses: string): Promise<string[]> {
  await repl.session.beginTurn();
  await repl.session.assertMany(clauses);
  const result = await repl.session.endTurn();
  return result.warnings ?? [];
}

describe('end_turn nondeterminism probe', () => {
  it('warns about a predicate that enumerates on fresh variables', async () => {
    const warnings = await commit('numbers(X) :- between(1, 500, X).');
    expect(warnings.join(' ')).toContain('numbers/1');
    expect(warnings.join(' ')).toMatch(/once\/1|!/);
  });

  it('follows pure delegates when probing for nondeterminism', async () => {
    const warnings = await commit('numbers(X) :- helper(X).\nhelper(X) :- between(1, 500, X).');
    expect(warnings.join(' ')).toContain('numbers/1');
  });

  it('still bounds recursive pure search without exception handlers', async () => {
    const warnings = await commit('spin :- spin.');
    expect(warnings.join(' ')).toContain('inference limit');
  });

  it('does not warn for a deterministic predicate', async () => {
    expect(await commit('double(X, Y) :- Y is X * 2.')).toEqual([]);
  });

  it('does not warn for a pure fact table', async () => {
    expect(await commit('color(red).\ncolor(green).\ncolor(blue).')).toEqual([]);
  });

  it('does not execute side effects hidden in local delegates', async () => {
    await commit('marker(clean).\nmutate :- retractall(marker(_)), assertz(marker(dirty)).\nwrapper :- mutate.');
    expect((await repl.session.execute('marker(clean)', 1)).solutions).toHaveLength(1);
    expect((await repl.session.execute('marker(dirty)', 1)).solutions).toHaveLength(0);
  });

  it('skips service loops, exception handlers and opaque/native capabilities (hard child-process deadline)', async () => {
    // An in-process test timeout cannot stop the original bug: synchronous WASM
    // starves Node's event loop. Isolate the regression under an OS-enforced kill.
    // Import built JS but load the current Prolog sources, not stale dist copies.
    const moduleURL = new URL('../dist/repl/index.js', import.meta.url).href;
    const loaderURL = new URL('../dist/prolog/loader.js', import.meta.url).href;
    const source = `
      import assert from 'node:assert/strict';
      import {createHarnessRepl} from ${JSON.stringify(moduleURL)};
      import {loadProlog} from ${JSON.stringify(loaderURL)};
      const repl=await createHarnessRepl({workspacePath:process.env.PROBE_WORKSPACE,model:'test-model',provider:'openai',autoLoadHarness:false});
      try {
        await repl.session.beginTurn();
        await repl.session.assertMany(\`service_loop(State) :- (catch(receive(M,60000),_,fail) -> (M==stop -> true;service_loop(State));service_loop(State)).
          retry :- (catch(throw(transient),_,fail) -> true;retry).
          delegate(State) :- service_loop(State).
          recursive(State) :- (member(_,State) -> recursive(State);receive(_)).\`);
        await repl.session.endTurn();
        const swipl=await loadProlog();const id=repl.session.getSessionId();
        const unsafe=['service_loop','retry','delegate','recursive'];
        for (const name of unsafe) {
          const arity=name==='retry'?0:1;
          const answer=swipl.prolog.query(\`deepclause_mi:repl_probe_nondeterminism('\${id}',\${name},\${arity},100,200000,Result)\`).once();
          assert.equal(answer.Result,'unsafe',name);
        }
        const primitives=['receive(_)','receive(_,60000)','spawn(worker,_)','serve(name,worker)','send(target,ping)','service_call(name,ping,_)','sleep(60)','assertz(marker(dirty))','call(_)','catch(true,_,true)','call_with_inference_limit(true,1000,_)','format(\"unexpected IO\",[])','opaque_missing(_)'];
        for (let i=0;i<primitives.length;i++) {
          const name='primitive_'+i;
          await repl.session.beginTurn();await repl.session.assertMany(name+' :- '+primitives[i]+'.');await repl.session.endTurn();
          const answer=swipl.prolog.query(\`deepclause_mi:repl_probe_nondeterminism('\${id}',\${name},0,100,200000,Result)\`).once();
          assert.equal(answer.Result,'unsafe',primitives[i]);
        }
        console.log('SAFE_PROBES_COMPLETE');
      } finally {await repl.dispose();}
    `;
    const {stdout} = await promisify(execFile)(process.execPath, ['--input-type=module', '-e', source], {
      env: {...process.env, PROBE_WORKSPACE: workspace, PROLOG_SRC_DIR: fileURLToPath(new URL('../src/prolog-src', import.meta.url))},
      timeout: 20000, killSignal: 'SIGKILL', maxBuffer: 1024*1024,
    });
    expect(stdout).toContain('SAFE_PROBES_COMPLETE');
  });

  it('does not probe side-effecting predicates (no model call)', async () => {
    // `greet/2` calls task/2; the probe must skip it rather than run the model.
    expect(await commit('greet(N) :- task("say hi", N).')).toEqual([]);
  });
});
