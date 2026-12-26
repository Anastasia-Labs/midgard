import { encodeMidgardTxOutput } from "@al-ft/midgard-core/codec";
import {
  ALICE_ADDR_BYTES,
  testOrderId,
} from "@al-ft/midgard-replica/tests/test-block-builder";
import { ForcedInclusionTxV1 } from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";
import { expect, it } from "vitest";

import { MgNodeProjectionStore } from "../src/projection/store.js";
import { bulkProjectionBlock } from "./support/bulk-projection.js";
import { makeOutRef } from "./support/chain-fixture.js";

it("keeps a transaction for two maturities and until its block is final, and its body only until then", async () => {
  const maturityMs = 10_000;
  const store = new MgNodeProjectionStore({
    path: ":memory:",
    blockMaturityMs: maturityMs,
  });
  const template = await bulkProjectionBlock(
    [makeOutRef("c1".repeat(32))],
    [
      encodeMidgardTxOutput({
        address: ALICE_ADDR_BYTES,
        value: { lovelace: 2_000_000n, assets: new Map() },
      }),
    ],
  );
  const hash = (n: number) => n.toString(16).padStart(56, "0");
  const txId = (n: number) => n.toString(16).padStart(64, "f");
  const refusedTxId = (n: number) => n.toString(16).padStart(64, "e");
  const orderId = (n: number) => testOrderId(n.toString(16).padStart(64, "0"));
  const rejectionOf = (tx_id: string) =>
    Data.to(
      {
        tx_id,
        submitted_source: {
          compact_cbor: "",
          witness_set_compact_cbor: "",
          field_preimage_lengths_cbor: "",
        },
        verdict: { ForcedTxInvalid: { reason: "EmptyInputs" } },
      },
      ForcedInclusionTxV1,
    );
  const apply = (n: number, startMs: number) =>
    store.applyBlock({
      ...template,
      headerHash: hash(n),
      prevHeaderHash: hash(n - 1),
      header: {
        ...template.header,
        startTime: BigInt(startMs),
        endTime: BigInt(startMs + 1_000),
      },
      spent: [],
      produced: new Map(),
      txIds: [txId(n)],
      transactions: [[txId(n), template.transactions[0]![1]]],
      view: {
        ...template.view,
        forced_transactions: [[orderId(n), rejectionOf(refusedTxId(n))]],
        forced_transaction_preimages: [[orderId(n), ""]],
      },
    });
  /** Of the transaction block `n` holds, which the one it judged invalid shares. */
  const levelOf = (n: number) =>
    store.readAtTip(undefined, (view) => {
      const level = view.queryTxStatus(Buffer.from(txId(n), "hex"))?.headLevel;
      expect(
        view.queryForcedRejection(Buffer.from(refusedTxId(n), "hex"))
          ?.headLevel,
      ).toBe(level);
      return level;
    });
  const recordsFrom = () =>
    store.readAtTip(undefined, (view) => view.queryTxRecordsFromMs());
  try {
    expect(recordsFrom()).toBeUndefined();
    apply(1, 0);
    apply(2, 5_000);
    apply(3, 100_000);
    // Long past the window, but not final yet.
    expect([levelOf(1), levelOf(2)]).toEqual(["landed", "landed"]);
    expect(recordsFrom()).toBe(0);

    store.applyHeadLevelChanges([{ headerHash: hash(1), headLevel: "final" }]);
    apply(4, 101_000);
    expect([levelOf(1), levelOf(2)]).toEqual([undefined, "landed"]);
    expect(recordsFrom()).toBe(5_000);

    store.applyHeadLevelChanges([
      { headerHash: hash(2), headLevel: "final" },
      { headerHash: hash(3), headLevel: "final" },
    ]);
    apply(5, 102_000);
    // Block 3 is final but younger than two maturities.
    expect([levelOf(2), levelOf(3)]).toEqual([undefined, "final"]);
    expect(recordsFrom()).toBe(100_000);
    expect(
      store.readAtTip(
        undefined,
        (view) => view.queryTxByHash(Buffer.from(txId(3), "hex"))?.txCbor,
      ),
    ).toBeUndefined();
    expect(
      store.readAtTip(
        undefined,
        (view) => view.queryTxByHash(Buffer.from(txId(4), "hex"))?.txCbor,
      ),
    ).toBeDefined();
  } finally {
    store.close();
  }
});
