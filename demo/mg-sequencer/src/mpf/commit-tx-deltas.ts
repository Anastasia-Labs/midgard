/**
 * Optional deltas and certificates for normal transactions. Missing cache
 * rows are rebuilt from the canonical bytes by the commit worker.
 */

import { Effect } from "effect";

import * as MempoolTxDeltasDB from "../database/mempoolTxDeltas.js";
import type { DatabaseError } from "../database/utils/common.js";
import * as Tx from "../database/utils/tx.js";
import type { Database } from "../services/index.js";
import {
  type AcceptedCommitMaterial,
  decodeAcceptedMaterial,
} from "./commit-material.js";

export type CommitTxDeltas = {
  /** Stored deltas by transaction id hex. */
  readonly deltas: ReadonlyMap<string, MempoolTxDeltasDB.TxDelta>;
  /** Stored material by transaction id hex. */
  readonly material: ReadonlyMap<string, AcceptedCommitMaterial>;
};

/** Reads the stored deltas and material of `candidates`. */
export const readCommitTxDeltas = (
  candidates: readonly Tx.EntryWithTimeStamp[],
): Effect.Effect<CommitTxDeltas, DatabaseError, Database> =>
  Effect.gen(function* () {
    const deltas = yield* MempoolTxDeltasDB.retrieveWithMaterial(
      candidates.map((entry) => entry[Tx.Columns.TX_ID]),
    );
    const material = new Map<string, AcceptedCommitMaterial>();
    for (const entry of candidates) {
      const txIdHex = entry[Tx.Columns.TX_ID].toString("hex");
      const delta = deltas.get(txIdHex);
      if (delta?.material === undefined) continue;
      const accepted = decodeAcceptedMaterial(
        delta.material,
        entry[Tx.Columns.TX],
        delta.spent,
      );
      if (accepted !== undefined) material.set(txIdHex, accepted);
    }
    return { deltas, material };
  });
