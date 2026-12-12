import { SqlClient } from "@effect/sql";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { initializeNodeDatabase } from "../src/commands/listen-startup.initialize-database.js";
import { MempoolTxDeltasDB } from "../src/database/index.js";
import * as Ledger from "../src/database/utils/ledger.js";
import { ContractDeploymentIdentity } from "../src/services/midgard-contracts.make-midgard-contract-runtime.js";
import { seedTxDeltas } from "./helpers/tx-deltas.js";
import { makeOutRefCbor } from "./midgard-output-helpers.js";
import { hex, run } from "./process-mpfs-withdrawal.fixture.js";
import { resetApplicationTables } from "./utils.js";

/** A transaction delta stores the commit material it is written with, the
 * read that asks for it returns it, and node start drops all of it. */
describe("tx-delta material", () => {
  const withMaterial = {
    txId: Buffer.alloc(32, 0xe1),
    spent: [makeOutRefCbor(0xe2)],
    produced: [
      {
        [Ledger.Columns.OUTREF]: makeOutRefCbor(0xe4),
        [Ledger.Columns.OUTPUT]: Buffer.from("a0", "hex"),
      },
    ],
    material: Buffer.from("0102030405", "hex"),
  };
  const without = { ...withMaterial, txId: Buffer.alloc(32, 0xe3) };
  delete (without as { material?: Buffer }).material;
  const stored = () =>
    MempoolTxDeltasDB.retrieveWithMaterial([withMaterial.txId, without.txId]);

  it("stores a delta's material and returns it", async () => {
    const found = await run(
      Effect.gen(function* () {
        yield* resetApplicationTables;
        yield* seedTxDeltas([withMaterial, without]);
        const first = yield* stored();
        const plain = yield* MempoolTxDeltasDB.retrieveByTxIds([
          withMaterial.txId,
        ]);
        return { first, plain };
      }),
    );
    expect(found.first.get(hex(withMaterial.txId))).toEqual(withMaterial);
    expect(found.first.get(hex(without.txId))).toEqual(without);
    // The plain read leaves the material in the database.
    expect(found.plain.get(hex(withMaterial.txId))).toEqual({
      ...without,
      txId: withMaterial.txId,
    });
  });

  it("refuses truncated values, malformed pairs and trailing bytes", async () => {
    await run(
      Effect.gen(function* () {
        yield* resetApplicationTables;
        yield* seedTxDeltas([withMaterial]);
        const sql = yield* SqlClient.SqlClient;
        for (const [spent, produced] of [
          ["8141", "80"], // truncated outref
          ["80", "818140"], // single element instead of a pair
          ["80", "81824041"], // truncated output
          ["8080", "80"],
          ["80", "8080"],
        ] as const) {
          yield* sql`UPDATE mempool_tx_deltas
          SET spent_cbor = ${Buffer.from(spent, "hex")}, produced_cbor = ${Buffer.from(produced, "hex")}
          WHERE tx_id = ${withMaterial.txId}`;
          expect((yield* Effect.flip(stored())).message).toBe(
            "Failed to decode tx deltas",
          );
        }
      }),
    );
  });

  it("is cleared at node start and the deltas kept", async () => {
    const found = await run(
      Effect.gen(function* () {
        yield* resetApplicationTables;
        yield* seedTxDeltas([withMaterial, without]);
        yield* initializeNodeDatabase.pipe(
          Effect.provideService(ContractDeploymentIdentity, {
            hubOraclePolicyId: undefined,
          } as never),
        );
        return yield* stored();
      }),
    );
    const { material: _, ...kept } = withMaterial;
    expect(found.get(hex(withMaterial.txId))).toEqual(kept);
    expect(found.get(hex(without.txId))).toEqual(without);
  });
});
