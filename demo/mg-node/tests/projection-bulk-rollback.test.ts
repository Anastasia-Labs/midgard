import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
} from "@al-ft/midgard-core/codec";
import {
  concatDaBlobs,
  daBlobId,
  decodeDaBlob,
  encodeDaBlockBytes,
} from "@al-ft/midgard-core/da-blob";
import { ALICE_ADDR_BYTES } from "@al-ft/midgard-replica/tests/test-block-builder";
import { encodeHeaderCbor } from "@al-ft/midgard-sdk/core";
import { afterEach, describe, expect, it } from "vitest";

import { PROJECTION_BULK_CHUNK_ROWS } from "../src/projection/bulk-write.js";
import { MgNodeProjectionReader } from "../src/projection/reader.js";
import {
  decodeUndoRows,
  encodeUndoRows,
  type LiveUtxoRow,
} from "../src/projection/schema.js";
import { MgNodeProjectionStore } from "../src/projection/store.js";
import { bulkProjectionBlock } from "./support/bulk-projection.js";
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
  it("paginates equal-time siblings in reverse replay order even when hashes sort oppositely", () => {
    const store = new MgNodeProjectionStore({ path: ":memory:" });
    try {
      const insert = store.db.prepare(`INSERT INTO landed_blocks
        (header_hash, parent_hash, utxos_root, start_time_ms, end_time_ms, block_time_ms,
         l2_transaction_count, deposit_count, withdrawal_count, forced_transaction_count,
         total_event_count, head_level, head_rank, seq)
        VALUES (?, ?, ?, ?, 2000, 2000, 1, 0, 0, 0, 1, 'landed', 0, ?)`);
      const hashes = [4, 3, 2, 1].map((value) => Buffer.alloc(28, value));
      for (const [i, hash] of hashes.entries()) {
        insert.run(
          hash,
          hashes[i - 1] ?? Buffer.alloc(28),
          Buffer.alloc(32),
          i === 0 ? 1000 : 2000,
          i + 1,
        );
      }
      // Queries return one extra row so a page knows whether to issue a cursor.
      const first = store.queryRecentBlocks({ limit: 2 });
      expect(first.map((row) => row.headerHash)).toEqual([
        hashes[3],
        hashes[2],
        hashes[1],
      ]);
      const next = store.queryRecentBlocks({ limit: 2, cursor: first[1]! });
      expect(next.map((row) => row.headerHash)).toEqual([hashes[1], hashes[0]]);
      store.db.exec("DELETE FROM landed_blocks WHERE seq > 2");
      expect(store.queryRecentBlocks({ limit: 2, cursor: first[1]! })).toEqual(
        next,
      );
    } finally {
      store.close();
    }
  });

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
    }

    // A long import can fail after another process has started serving the old tip.
    const anchorHash = "aa".repeat(28);
    const anchorRoot = "11".repeat(32);
    const reader = new MgNodeProjectionReader({
      path: join(dir, "projection.sqlite"),
    });
    cleanups.push(() => reader.close());
    const aliceRows = () =>
      reader.querySpendableUtxosByAddress({ address: ALICE_ADDR, limit: 200 })
        .rows;
    const bootstrap = (
      headerHash: string,
      utxosRoot: string,
      entries: () => AsyncIterable<(typeof seedEntries)[number]>,
    ) =>
      store.applySnapshotBootstrap({
        headerHash,
        utxosRoot,
        headLevel: "final",
        ledger: { root: utxosRoot, entries } as Parameters<
          MgNodeProjectionStore["applySnapshotBootstrap"]
        >[0]["ledger"],
      });
    const oldHash = "bb".repeat(28);
    await bootstrap(oldHash, "22".repeat(32), async function* () {
      yield seedEntries[0]!;
    });
    reader.refreshMeta();
    expect(aliceRows()).toHaveLength(1);
    await expect(
      bootstrap(anchorHash, anchorRoot, async function* () {
        yield* seedEntries;
        expect(aliceRows()).toHaveLength(1);
        throw new Error("snapshot stream interrupted");
      }),
    ).rejects.toThrow("snapshot stream interrupted");
    expect(store.tip()?.headerHash).toBe(oldHash);
    expect(
      store.querySpendableUtxosByAddress({ address: ALICE_ADDR, limit: 200 })
        .rows,
    ).toHaveLength(1);
    await bootstrap(anchorHash, anchorRoot, async function* () {
      yield* seedEntries;
    });
    reader.refreshMeta();
    expect(reader.tip()?.headerHash).toBe(anchorHash);
    expect(aliceRows().map(({ outref }) => outref)).toEqual(
      seedEntries
        .filter(({ output }) => output.equals(aliceOut))
        .map(({ outRef }) => outRef)
        .sort(Buffer.compare),
    );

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

    const block = await bulkProjectionBlock(
      seedEntries.map(({ outRef }) => outRef),
      Array.from({ length: PRODUCED_COUNT }, (_, i) =>
        i < 40
          ? bobOut
          : i < 80
            ? aliceOut
            : extraOutputs[i % extraOutputs.length]!,
      ),
    );
    const { headerHash: blockHash, txIds } = block;
    const hash = Buffer.from(blockHash, "hex");
    const entries = await decodeDaBlob(block.payloadEnvelopeCbor);
    const blobs = await Promise.all([
      encodeDaBlockBytes(entries.slice(0, PROJECTION_BULK_CHUNK_ROWS)),
      encodeDaBlockBytes(entries.slice(PROJECTION_BULK_CHUNK_ROWS)),
    ]);
    store.applyBlock({ ...block, payloadEnvelopeCbor: concatDaBlobs(blobs) });

    expect(store.queryRetainedManifest(hash)).toEqual({
      header: encodeHeaderCbor(block.header),
      blobs: blobs.map((blob) => ({
        blobId: daBlobId(blob),
        byteLength: blob.length,
      })),
    });
    for (const blob of blobs) {
      expect(store.queryRetainedBlob(daBlobId(blob))).toEqual(blob);
    }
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

    expect(store.queryRetainedManifest(hash)).toBeUndefined();
    for (const blob of blobs) {
      expect(store.queryRetainedBlob(daBlobId(blob))).toBeUndefined();
    }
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
