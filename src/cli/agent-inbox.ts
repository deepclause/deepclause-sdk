import type { DMLEvent } from '../types.js';
import type { AgentInboxStatus } from '../repl/agent-inbox.js';
import type { HarnessRepl } from '../repl/index.js';

export type CliInput<T> = { kind: 'input'; value: T } | { kind: 'inbox' };

/** The terminal owns scheduling: delivery is another operation in its input loop,
 * never a detached SDK turn competing with readline, a picker, or a human turn. */
export class CliAgentInbox {
  private ready = false;
  private listeners = new Set<() => void>();

  get hasReady(): boolean { return this.ready; }

  status(status: AgentInboxStatus): void {
    if (!status.pending || status.paused) this.ready = false;
  }

  notify(status: AgentInboxStatus): void {
    this.ready = Boolean(status.pending && !status.paused);
    if (this.ready) for (const listener of this.listeners) listener();
  }

  reset(): void { this.ready = false; }

  /** A losing input promise is NOT cancelled. Stream hosts reuse it on the next
   * iteration; editor hosts explicitly detach their idle prompt, retaining its draft.
   * Promise.race gives an already submitted human line priority over a wakeup. */
  async waitForInput<T>(input: Promise<T>): Promise<CliInput<T>> {
    let wake!: () => void;
    const ready = new Promise<void>(resolve => { wake = resolve; });
    this.listeners.add(wake);
    if (this.ready) wake();
    try {
      return await Promise.race([
        input.then(value => ({ kind: 'input' as const, value })),
        ready.then(() => ({ kind: 'inbox' as const })),
      ]);
    } finally { this.listeners.delete(wake); }
  }

  async drain(repl: HarnessRepl, render: (event: DMLEvent) => void, signal?: AbortSignal): Promise<void> {
    if (!this.ready) return;
    this.ready = false;
    // One message at a time: queued human input gets a chance between deliveries.
    for await (const event of repl.session.processAgentInbox({ signal })) render(event);
  }
}
