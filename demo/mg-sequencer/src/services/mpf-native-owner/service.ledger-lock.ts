/**
 * Serializes promotions, `retain` calls, and canonical root restores on the
 * native owner so a `retain` never drops a root concurrently being promoted
 * or restored.
 */
import type { LedgerStore } from "@al-ft/midgard-fault-proofs/ledger-store";

/** What `LedgerStore.retain` resolves to. */
export type LedgerRetention = Awaited<ReturnType<LedgerStore["retain"]>>;

export const createOwnerLedgerLock = () => {
  let tail: Promise<unknown> = Promise.resolve();
  let lastRetain: Promise<unknown> = Promise.resolve();
  const run = <T>(task: () => Promise<T>): Promise<T> => {
    const result = tail.then(task, task);
    tail = result.catch(() => undefined);
    return result;
  };
  return {
    run,
    retain: (
      task: () => Promise<LedgerRetention>,
    ): Promise<LedgerRetention> => {
      const retaining = run(task);
      lastRetain = retaining.catch(() => undefined);
      return retaining;
    },
    deleted: (): Promise<unknown> => lastRetain,
  };
};
