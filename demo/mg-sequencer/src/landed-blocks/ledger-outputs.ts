/**
 * The ledger store's output reader: the output bytes of a UTxO by its
 * out-ref, from `confirmed_ledger` first, then from the produced outputs of
 * any landed block still in `node_landed_blocks`, then from the
 * `confirmed_ledger` rows a fold spent (`node_confirmed_ledger_spent`).
 *
 * The first two hold every output of a root on the processed chain from
 * the confirmed frontier to its newest processed block: the frontier's
 * ledger is `confirmed_ledger`, and each block after it is a landed row
 * that is not yet folded. The third keeps a confirmed root older than the
 * frontier readable while the fold that left it can still be unfolded: a
 * peer may be fetching that root's ledger snapshot while the node folds.
 * An out-ref names its output's bytes (the transaction id hashes the body),
 * so a row that a later block spent, or one that is removed, still answers
 * truthfully; the trie, not this reader, decides whether a ledger holds the
 * out-ref.
 *
 * Query the three indexes on one snapshot. A fold can move outputs
 * between these tables while a peer reads a ledger snapshot.
 */
import type { OutRefHex } from "@al-ft/midgard-fault-proofs/ledger-store";
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import {
  type DatabaseError,
  sqlErrorToDatabaseError,
} from "../database/utils/common.js";
import { byteaArray } from "../database/utils/statement-size.js";
import type { Database } from "../services/database.js";

type OutputRow = { outref: Buffer; output: Buffer };

/** Outputs in request order, with `undefined` where no table has the key. */
export const readLedgerOutputs = (
  outRefs: readonly OutRefHex[],
): Effect.Effect<(Buffer | undefined)[], DatabaseError, Database> =>
  Effect.gen(function* () {
    if (outRefs.length === 0) return [];
    const sql = yield* SqlClient.SqlClient;
    const keys = byteaArray(
      sql,
      outRefs.map((hex) => Buffer.from(hex, "hex")),
    );
    const rows = yield* sql<OutputRow>`
      WITH requested AS (SELECT unnest(${keys}::bytea[]) AS outref)
      SELECT outref, output FROM requested JOIN confirmed_ledger USING (outref)
      UNION ALL
      SELECT outref, output FROM requested JOIN node_landed_outputs USING (outref)
      UNION ALL
      SELECT outref, output FROM requested JOIN node_confirmed_ledger_spent USING (outref)`;
    const found = new Map<string, Buffer>();
    for (const row of rows) found.set(row.outref.toString("hex"), row.output);
    return outRefs.map((key) => found.get(key));
  }).pipe(
    sqlErrorToDatabaseError(
      "node_landed_outputs",
      "Failed to read ledger outputs",
    ),
  );
