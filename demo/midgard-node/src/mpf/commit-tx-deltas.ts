/**
 * What the mempool stored with a block's candidate transactions: their ledger
 * deltas and, for the ones the submit check derived it for, commit material.
 * A block commit reads it once, before it plans the block.
 */

import { Effect } from "effect";

import * as MempoolTxDeltasDB from "../database/mempoolTxDeltas.js";
import type { DatabaseError } from "../database/utils/common.js";
import * as Tx from "../database/utils/tx.js";
import type { Database } from "../services/index.js";
import {
  type CommitMaterial,
  decodeCommitMaterial,
} from "./commit-material.js";

export type CommitTxDeltas = {
  /** Stored deltas by transaction id hex. */
  readonly deltas: ReadonlyMap<string, MempoolTxDeltasDB.TxDelta>;
  /** Stored material by transaction id hex; a row whose material does not
   * frame is derived as if it had none. */
  readonly material: ReadonlyMap<string, CommitMaterial>;
};

/** Reads the stored deltas and material of `candidates`. */
export const readCommitTxDeltas = (
  candidates: readonly Tx.EntryWithTimeStamp[],
): Effect.Effect<CommitTxDeltas, DatabaseError, Database> =>
  Effect.gen(function* () {
    const deltas = yield* MempoolTxDeltasDB.retrieveWithMaterial(
      candidates.map((entry) => entry[Tx.Columns.TX_ID]),
    );
    const material = new Map<string, CommitMaterial>();
    for (const entry of candidates) {
      const txIdHex = entry[Tx.Columns.TX_ID].toString("hex");
      const stored = deltas.get(txIdHex)?.material;
      if (stored === undefined) continue;
      const decoded = decodeCommitMaterial(stored);
      if (decoded === undefined) continue;
      material.set(txIdHex, decoded);
    }
    return { deltas, material };
  });
