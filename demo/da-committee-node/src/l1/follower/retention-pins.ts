import type { FactStore } from "@al-ft/midgard-l1-follower";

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
  store: Pick<FactStore, "pinRetained">,
): CommitteeL1Retention => {
  let retained: (() => readonly string[]) | undefined;
  let written: string | undefined;
  let failure: string | undefined;

  const write = async (added?: string) => {
    let key: string | undefined;
    await store.pinRetained({
      retained: async () => true,
      insert: async (tx) => {
        const insert = (hash: string) =>
          tx.query(
            `INSERT INTO ${COMMITTEE_PINNED_TXS_TABLE} (tx_hash) VALUES (?) ON CONFLICT (tx_hash) DO NOTHING`,
            [Buffer.from(hash, "hex")],
          );
        if (added !== undefined) {
          await insert(added);
          return;
        }
        // Snapshot both the journal and the pins under the cursor lock.
        // A concurrent add can change the journal while sync waits for it.
        const hashes = retained!();
        key = hashes.join(",");
        const targets = new Set(hashes);
        const held = await tx.query(
          `SELECT tx_hash FROM ${COMMITTEE_PINNED_TXS_TABLE}`,
        );
        for (const row of held) {
          const hash = Buffer.from(row.tx_hash as Uint8Array);
          if (!targets.delete(hash.toString("hex"))) {
            await tx.query(
              `DELETE FROM ${COMMITTEE_PINNED_TXS_TABLE} WHERE tx_hash = ?`,
              [hash],
            );
          }
        }
        for (const hash of targets) await insert(hash);
      },
    });
    written = key;
  };

  return {
    bind: (source) => {
      retained = source;
      written = undefined;
    },
    sync: async () => {
      if (retained === undefined) return;
      try {
        if (retained().join(",") !== written) await write();
        failure = undefined;
      } catch (error) {
        failure = error instanceof Error ? error.message : String(error);
        throw error;
      }
    },
    add: write,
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
