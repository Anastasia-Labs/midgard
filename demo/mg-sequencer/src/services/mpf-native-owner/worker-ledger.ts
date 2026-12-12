/**
 * A ledger as a worker thread reads it. The ledger LevelDB is open only on
 * the owner's thread, so a worker asks the owner for trie nodes by hash over
 * its worker port (`readNodes`); outputs come from the caller's reader.
 */
import {
  type Ledger,
  ledgerAt,
  type LedgerSource,
  type NodeHash,
  type StoredNode,
} from "@al-ft/midgard-fault-proofs/ledger-store";

import type { NativeMpfWorkerPortClient } from "./client.js";

type QueuedRead = {
  readonly hash: NodeHash;
  promise?: Promise<StoredNode | undefined>;
  readonly resolve: (node: StoredNode | undefined) => void;
  readonly reject: (reason: unknown) => void;
};

/**
 * Read membership at the persisted root in one batch. Proofs and overlays
 * still walk trie nodes read from the owner through
 * `client` and its outputs through `outputs`. A node is asked for once per
 * ledger and its applies: a hash names its node's content, and concurrent
 * misses in the same turn coalesce into one `readNodes` call.
 */
export const workerLedger = (
  client: Pick<NativeMpfWorkerPortClient, "readNodes"> &
    Pick<LedgerSource, "readMembership">,
  root: string,
  outputs: LedgerSource["outputs"],
): Ledger => {
  const nodes = new Map<NodeHash, Promise<StoredNode | undefined>>();
  let queued: QueuedRead[] = [];
  let flushScheduled = false;

  const flush = (): void => {
    flushScheduled = false;
    if (queued.length === 0) return;
    const batch = queued;
    queued = [];
    const hashes = batch.map((entry) => entry.hash);
    const rejectBatch = (cause: unknown) => {
      for (const entry of batch) {
        if (nodes.get(entry.hash) === entry.promise) nodes.delete(entry.hash);
        entry.reject(cause);
      }
    };
    let request: Promise<readonly (StoredNode | undefined)[]>;
    try {
      request = client.readNodes(hashes);
    } catch (cause) {
      rejectBatch(cause);
      return;
    }
    void request.then((results) => {
      if (results.length !== hashes.length) {
        rejectBatch(
          new Error(
            `Native owner readNodes returned ${results.length.toString()} node(s) for ${hashes.length.toString()} hash(es)`,
          ),
        );
        return;
      }
      for (let index = 0; index < batch.length; index += 1) {
        batch[index]!.resolve(results[index]);
      }
    }, rejectBatch);
  };

  return ledgerAt(root, {
    node: (hash) => {
      let pending = nodes.get(hash);
      if (pending === undefined) {
        let entry!: QueuedRead;
        pending = new Promise<StoredNode | undefined>((resolve, reject) => {
          entry = { hash, resolve, reject };
          queued.push(entry);
        });
        entry.promise = pending;
        nodes.set(hash, pending);
        if (!flushScheduled) {
          flushScheduled = true;
          queueMicrotask(flush);
        }
      }
      return pending;
    },
    readMembership: client.readMembership?.bind(client),
    outputs,
  });
};
