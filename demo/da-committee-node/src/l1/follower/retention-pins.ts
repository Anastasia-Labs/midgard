import { type FactStore, pinRetainedIn } from "@al-ft/midgard-l1-follower";

import { COMMITTEE_PINNED_TXS_TABLE } from "./queue-table.js";

export const COMMITTEE_RETENTION_PIN_FAILED = "committee_retention_pin_failed";

export type CommitteeL1Retention = Readonly<{
  bind(retained: () => readonly string[]): void;
  sync(): Promise<void>;
  add(hash: string): Promise<void>;
  reasons(): readonly string[];
}>;

/**
 * Keep the responder’s own transactions past the follower’s prune window.
 * Pin each intent before submission. A restart preserves existing pins until
 * the responder has opened its journal, which names all live intents.
 */
export const committeeL1Retention = (
  store: Pick<FactStore, "transaction" | "dialect">,
): CommitteeL1Retention => {
  let retained: (() => readonly string[]) | undefined;
  let written: string | undefined;
  let failure: string | undefined;

  const write = (added?: string) =>
    store.transaction("write", async (tx) => {
      // Read the journal under the writer lock so a concurrent add cannot
      // be lost to an older snapshot of the journal.
      const targets = new Set(added === undefined ? retained!() : [added]);
      const held = new Set(
        (
          await tx.query(`SELECT tx_hash FROM ${COMMITTEE_PINNED_TXS_TABLE}`)
        ).map((row) => Buffer.from(row.tx_hash as Uint8Array).toString("hex")),
      );
      for (const hash of targets) {
        if (held.has(hash)) continue;
        await pinRetainedIn(tx, store.dialect, {
          retained: async () => true,
          insert: async () => {
            await tx.query(
              `INSERT INTO ${COMMITTEE_PINNED_TXS_TABLE} (tx_hash) VALUES (?)`,
              [Buffer.from(hash, "hex")],
            );
          },
        });
      }
      if (added === undefined) {
        for (const hash of held) {
          if (targets.has(hash)) continue;
          await tx.query(
            `DELETE FROM ${COMMITTEE_PINNED_TXS_TABLE} WHERE tx_hash = ?`,
            [Buffer.from(hash, "hex")],
          );
        }
      }
    });

  return {
    bind: (source) => {
      retained = source;
      written = undefined;
    },
    sync: async () => {
      if (retained === undefined) return;
      try {
        const key = retained().join(",");
        if (key !== written) {
          await write();
          written = key;
        }
        failure = undefined;
      } catch (error) {
        failure = error instanceof Error ? error.message : String(error);
        throw error;
      }
    },
    add: async (hash) => {
      await write(hash);
      written = undefined;
    },
    reasons: () =>
      failure === undefined
        ? []
        : [`${COMMITTEE_RETENTION_PIN_FAILED}: ${failure}`],
  };
};

/** Wraps `store` so every prune step first brings the committee's pins current. */
export const pruneAfterPins = (
  store: FactStore,
  retention: Pick<CommitteeL1Retention, "sync">,
): FactStore => ({
  ...store,
  prune: async (budget) => {
    await retention.sync();
    return store.prune(budget);
  },
});
