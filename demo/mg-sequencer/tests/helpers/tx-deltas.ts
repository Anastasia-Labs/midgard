import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import * as MempoolTxDeltasDB from "../../src/database/mempoolTxDeltas.js";
import { insertableParts } from "../../src/database/utils/statement-size.js";

/** Seed synthetic deltas in fixtures that bypass admission. */
export const seedTxDeltas = (deltas: readonly MempoolTxDeltasDB.TxDelta[]) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const rows = deltas.map(({ txId, spent, produced, material }) => ({
      tx_id: txId,
      spent_cbor: MempoolTxDeltasDB.encodeSpentCbor(spent),
      produced_cbor: MempoolTxDeltasDB.encodeProducedCbor(produced),
      material: material ?? null,
    }));
    for (const part of insertableParts(rows))
      yield* sql`INSERT INTO mempool_tx_deltas ${sql.insert(part)}`;
  });
