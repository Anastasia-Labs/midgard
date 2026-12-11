import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
} from "@al-ft/midgard-core/codec";
import type { ReplicaAppliedBlock } from "@al-ft/midgard-replica";
import { ALICE_ADDR_BYTES } from "@al-ft/midgard-replica/tests/test-block-builder";
import { afterEach, describe, expect, it } from "vitest";

import { PROJECTION_BULK_CHUNK_ROWS } from "../src/projection/bulk-write.js";
import {
  decodeUndoRows,
  encodeUndoRows,
  type LiveUtxoRow,
} from "../src/projection/schema.js";
import { MgNodeProjectionStore } from "../src/projection/store.js";
import {
  ALICE_ADDR,
  BOB_ADDR,
  BOB_ADDR_BYTES,
} from "./support/chain-fixture.js";

const cleanups: (() => void)[] = [];

afterEach(() => {
  while (cleanups.length > 0) cleanups.pop()!();
});

const makeHash32 = (seed: number, salt: number): Buffer => {
  const buf = Buffer.alloc(32);
  buf.writeUInt32BE(seed, 0);
  buf.fill(salt & 0xff, 4, 28);
  buf.writeUInt32BE((seed * 2654435761) >>> 0, 28);
  return buf;
};

describe("MgNodeProjectionStore multi-chunk bulk write & rollback integrity", () => {
  it("round-trips >64-row applyBlock and applyRollback bit-for-bit across bulk chunks and undo encoding", async () => {
    // 150 rows = 2 full 64-row bulk chunks + 22 remainder rows.
    const SPENT_COUNT = PROJECTION_BULK_CHUNK_ROWS * 2 + 22;
    const PRODUCED_COUNT = PROJECTION_BULK_CHUNK_ROWS * 2 + 12;

    const dir = mkdtempSync(join(tmpdir(), "mg-node-bulk-rollback-"));
    cleanups.push(() => rmSync(dir, { recursive: true, force: true }));
    const store = new MgNodeProjectionStore({
      path: join(dir, "projection.sqlite"),
    });
    cleanups.push(() => store.close());

    const aliceOut = encodeMidgardTxOutput({
      address: ALICE_ADDR_BYTES,
      value: { lovelace: 2_000_000n, assets: new Map() },
    });
    const bobOut = encodeMidgardTxOutput({
      address: BOB_ADDR_BYTES,
      value: { lovelace: 3_000_000n, assets: new Map() },
    });
    const extraOutputs: Buffer[] = [aliceOut, bobOut];
    for (let i = 2; i < 16; i += 1) {
      const addrBytes = Buffer.alloc(29);
      addrBytes[0] = 0x60;
      addrBytes.writeUInt32BE(i * 101 + 7, 1);
      extraOutputs.push(
        encodeMidgardTxOutput({
          address: addrBytes,
          value: { lovelace: 1_500_000n + BigInt(i), assets: new Map() },
        }),
      );
    }

    const seedEntries: { outRef: Buffer; output: Buffer }[] = [];
    const spentHexes: string[] = [];
    for (let i = 0; i < SPENT_COUNT; i += 1) {
      const outRef = encodeMidgardSpendInputItem({
        txId: makeHash32(i + 1, 0x11),
        outputIndex: i % 3,
      });
      const output =
        i < 70
          ? aliceOut
          : i < 100
            ? bobOut
            : extraOutputs[i % extraOutputs.length]!;
      seedEntries.push({ outRef, output });
      spentHexes.push(outRef.toString("hex"));
    }

    // Bootstrap >64 live UTxOs via extractOutputAddressFast + bulkUpsertUtxos.
    const anchorHash = "aa".repeat(28);
    const anchorRoot = "11".repeat(32);
    await store.applySnapshotBootstrap({
      headerHash: anchorHash,
      utxosRoot: anchorRoot,
      headLevel: "final",
      ledger: {
        root: anchorRoot,
        entries: async function* () {
          for (const entry of seedEntries) yield entry;
        },
      } as unknown as Parameters<
        MgNodeProjectionStore["applySnapshotBootstrap"]
      >[0]["ledger"],
    });

    const dumpLiveUtxos = () =>
      (
        store.db
          .prepare(
            "SELECT outref, address, output_cbor FROM live_utxos ORDER BY outref ASC",
          )
          .all() as {
          outref: Uint8Array;
          address: string;
          output_cbor: Uint8Array;
        }[]
      ).map((r) => ({
        outref: Buffer.from(r.outref).toString("hex"),
        address: r.address,
        outputCbor: Buffer.from(r.output_cbor).toString("hex"),
      }));

    const preBlockSnapshot = dumpLiveUtxos();
    expect(preBlockSnapshot).toHaveLength(SPENT_COUNT);

    // Verify encodeUndoRows / decodeUndoRows round-trip directly on >64 rows.
    const undoInputRows: LiveUtxoRow[] = preBlockSnapshot.map((r) => ({
      outref: Buffer.from(r.outref, "hex"),
      address: r.address,
      outputCbor: Buffer.from(r.outputCbor, "hex"),
    }));
    const roundTripped = decodeUndoRows(encodeUndoRows(undoInputRows));
    expect(roundTripped).toHaveLength(SPENT_COUNT);
    for (let i = 0; i < SPENT_COUNT; i += 1) {
      expect(roundTripped[i]!.outref.equals(undoInputRows[i]!.outref)).toBe(
        true,
      );
      expect(roundTripped[i]!.address).toBe(undoInputRows[i]!.address);
      expect(
        roundTripped[i]!.outputCbor.equals(undoInputRows[i]!.outputCbor),
      ).toBe(true);
    }

    const producedMap = new Map<string, Buffer>();
    const txIds: string[] = [];
    const transactions: (readonly [string, string])[] = [];
    const txCborHex = Buffer.alloc(96, 0xab).toString("hex");
    for (let i = 0; i < PRODUCED_COUNT; i += 1) {
      const txId = makeHash32(i + 1, 0x22);
      const txIdHex = txId.toString("hex");
      txIds.push(txIdHex);
      transactions.push([txIdHex, txCborHex]);
      const outRef = encodeMidgardSpendInputItem({ txId, outputIndex: 0 });
      producedMap.set(
        outRef.toString("hex"),
        i < 40
          ? bobOut
          : i < 80
            ? aliceOut
            : extraOutputs[i % extraOutputs.length]!,
      );
    }

    const blockHash = "bb".repeat(28);
    store.applyBlock({
      headerHash: blockHash,
      prevHeaderHash: anchorHash,
      header: {
        prevUtxosRoot: anchorRoot,
        utxosRoot: "22".repeat(32),
        transactionsRoot: "33".repeat(32),
        depositsRoot: "44".repeat(32),
        withdrawalsRoot: "55".repeat(32),
        forcedTransactionsRoot: "66".repeat(32),
        startTime: 10_000n,
        endTime: 20_000n,
        operatorVkey: "77".repeat(28),
      },
      blockTimeMs: 10_000,
      anchorSlot: 100,
      anchorHeight: 10,
      headLevel: "landed",
      txIds,
      depositIds: [],
      withdrawalIds: [],
      forcedTxIds: [],
      spent: spentHexes,
      produced: producedMap,
      transactions,
      payloadEnvelopeCbor: Buffer.alloc(128, 0xcd),
      payload: {
        block_body: {
          txs: [],
          deposits: [],
          withdrawals: [],
          forced_txs: [],
        },
      },
    } as unknown as ReplicaAppliedBlock);

    expect(dumpLiveUtxos()).toHaveLength(PRODUCED_COUNT);
    expect(
      store.querySpendableUtxosByAddress({ address: ALICE_ADDR, limit: 200 })
        .rows.length,
    ).toBeGreaterThanOrEqual(40);
    expect(
      store.querySpendableUtxosByAddress({ address: BOB_ADDR, limit: 200 }).rows
        .length,
    ).toBeGreaterThanOrEqual(40);
    expect(
      store.queryTxByHash(Buffer.from(txIds[PRODUCED_COUNT - 1]!, "hex")),
    ).toBeDefined();

    // Roll back the multi-chunk block: exercises bulkDeleteUtxos (>64 produced)
    // and bulkUpsertUtxos (>64 restored spent rows decoded from block_undo).
    store.applyRollback({
      reason: "reorg",
      rolledBackHeaders: [blockHash],
      toHeaderHash: anchorHash,
      toUtxosRoot: anchorRoot,
    });

    expect(dumpLiveUtxos()).toEqual(preBlockSnapshot);
    expect(store.tip()).toMatchObject({
      headerHash: anchorHash,
      utxosRoot: anchorRoot,
      seq: 0,
    });
    expect(store.queryTxByHash(Buffer.from(txIds[0]!, "hex"))).toBeUndefined();
    const undoRemaining = (
      store.db.prepare("SELECT COUNT(*) AS c FROM block_undo").get() as {
        c: number;
      }
    ).c;
    expect(undoRemaining).toBe(0);
  });
});
