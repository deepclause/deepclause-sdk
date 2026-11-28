/** Real terminal/input-loop fixture. No credentials, provider traffic or legacy paths. */
import { createHarnessRepl } from '../../src/repl/index.js';
import { ReplRenderer } from '../../src/repl/render.js';
import { ReplStatusTracker } from '../../src/repl/status.js';
import { CliAgentInbox } from '../../src/cli/agent-inbox.js';
import { runInteractive, runNonInteractive, runTui, type ReplRuntime } from '../../src/cli/repl.js';

const workspace = process.argv[2];
const mode = process.argv[3];
const hookless = process.argv[4] === 'hookless';
const inbox = new CliAgentInbox();
const tracker = new ReplStatusTracker({ model: { id: 'test', provider: 'openai', reasoning: false } });
const repl = await createHarnessRepl({
  workspacePath: workspace, model: 'test', provider: 'openai', mode: 'work', autoLoadHarness: false,
  history: { dir: '.pi/deepclause/repl' },
  onAgentInboxReady: status => inbox.notify(status),
  onAgentInboxEvent: event => { if (event.agentInbox) inbox.status(event.agentInbox); },
  llmBackend: { complete: async request => {
    if (hookless) {
      const slow = request.messages.at(-1)?.content === 'slow';
      if (slow) {
        request.onText?.('slow model started');
        await new Promise(resolve => setTimeout(resolve, 700));
      }
      const text = slow ? 'slow completed' : 'echo: queued human';
      request.onText?.(text);
      return { text };
    }
    request.onText?.('continued background answer');
    // Keep the turn active so terminal tests also submit/queue real human input
    // during a background response, rather than only between fast direct replies.
    await new Promise(resolve => setTimeout(resolve, 300));
    return { text: 'continued background answer' };
  } },
});
const loaded = await repl.session.loadCode(`
shell(_{kind:agent,system:"Test",host_tools:[],tools:[],workflows:[],inbox:_{sources:[process]}${hookless ? '' : ',hooks:_{on_message:"message"}'}}).
message(C,S,S,D) :- get_dict(source,C,Source),get_dict(message,C,T),
 ( Source==user ->
   ( T=="start" -> agent_self(Main),spawn(worker(Main),_),D=reply("launch acknowledged")
   ; T=="start serial" -> agent_self(Main),spawn(serial_worker(Main),Pid),register(inbox_test_worker,Pid),D=reply("launch acknowledged")
   ; T=="ask" -> agent_self(Main),spawn(ask_worker(Main),_),D=reply("question scheduled")
   ; T=="foreground" -> whereis(inbox_test_worker,Pid),send(Pid,go),sleep(650),D=reply("foreground finished")
   ; T=="slow" -> sleep(700),D=reply("slow completed")
   ; format(string(E),"echo: ~s",[T]),D=reply(E))
 ; T=="ask" -> input("Background confirmation",A),format(string(E),"confirmed: ~s",[A]),D=reply(E)
 ; T=="consume" -> D=consume
 ; T=="continue" -> D=continue
 ; D=reply(T)).
worker(Main) :- sleep(500),agent_post(Main,message{text:"background result"},_),
 sleep(200),agent_post(Main,message{text:"consume"},_),
 sleep(200),agent_post(Main,message{text:"continue"},_).
serial_worker(Main) :- receive(go,10000),worker(Main).
ask_worker(Main) :- sleep(500),agent_post(Main,message{text:"ask"},_).
`);
if (loaded.error) throw new Error(loaded.error);
const renderer = new ReplRenderer({ mode: mode === 'stream' ? 'json' : 'plain', onEvent: e => tracker.observe(e) });
const runtime: ReplRuntime = {
  mode: 'work', details: false, repl, renderer, workspace, promptPrefix: 'work> ',
  toolset: {} as ReplRuntime['toolset'], version: 'test', model: 'test', backend: 'env',
  reasoning: false, reasoningMode: 'off', sessionId: repl.session.getSessionId(), harnessName: 'fixture',
  historyEnabled: true, inputHistory: [], statusSnapshot: () => tracker.snapshot(),
  observeEvent: event => tracker.observe(event), tuiMode: 'on',
  setOnInput: handler => repl.setOnInput(handler), agentInbox: inbox,
};
try {
  if (mode === 'tui') await runTui(runtime, {});
  else {
    renderer.writeLine('fixture ready');
    if (mode === 'plain') await runInteractive(runtime, {});
    else await runNonInteractive(runtime, {});
  }
} finally { await repl.dispose(); }
