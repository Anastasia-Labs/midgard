import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { daBlobId, splitDaBlockBytes } from "@al-ft/midgard-core/da-blob";
import { EMPTY_LEDGER_ROOT } from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  createEagerLandedTipDriver,
  openReplicaLedgerStore,
} from "@al-ft/midgard-replica";
import {
  ALICE_ADDR_BYTES,
  buildTestBlock,
  type BuiltTestBlock,
  queuedFrom,
} from "@al-ft/midgard-replica/tests/test-block-builder";
import * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import { MgNodeProjectionStore } from "../src/projection/store.js";
import {
  ALICE_ADDR,
  BOB_ADDR,
  BOB_ADDR_BYTES,
  BOB_KEY,
  makeOutRef,
  MutableTestChainSource,
} from "./support/chain-fixture.js";

// A failed SQLite write must leave the driver able to retry that same delta.
const abortProjectionWrite = async (
  projection: MgNodeProjectionStore,
  driver: ReturnType<typeof createEagerLandedTipDriver>,
  operation: "INSERT" | "UPDATE OF head_level" | "DELETE",
) => {
  projection.db
    .exec(`CREATE TEMP TRIGGER fail_write BEFORE ${operation} ON landed_blocks
    BEGIN SELECT RAISE(ABORT, 'projection write failed'); END`);
  try {
    await expect(driver.sync()).rejects.toThrow("projection write failed");
  } finally {
    projection.db.exec("DROP TRIGGER fail_write");
  }
};

const deposit = (txHashHex: string, prev?: BuiltTestBlock) =>
  buildTestBlock({
    prevHeaderHash: prev?.headerHash ?? SDK.GENESIS_HEADER_HASH,
    preLedger: prev?.postLedger ?? new Map(),
    endTime: (prev?.header.endTime ?? 0n) + 10_000n,
    actions: [{ kind: "deposit", outRef: makeOutRef(txHashHex), txHashHex }],
  });

const snapshotTables = (store: MgNodeProjectionStore) => {
  const dump = (sql: string) =>
    store.db
      .prepare(sql)
      .all()
      .map((row) =>
        Object.fromEntries(
          Object.entries(row as Record<string, unknown>).map(([k, v]) => [
            k,
            v instanceof Uint8Array ? Buffer.from(v).toString("hex") : v,
          ]),
        ),
      );
  return {
    liveUtxos: dump(
      "SELECT outref, address, output_cbor, produced_seq, spent_seq FROM live_utxos ORDER BY outref ASC",
    ),
    landedBlocks: dump(
      `SELECT header_hash, parent_hash, utxos_root, start_time_ms, end_time_ms,
         block_time_ms, l2_transaction_count, deposit_count, withdrawal_count,
         forced_transaction_count, total_event_count, head_level
       FROM landed_blocks ORDER BY end_time_ms ASC, header_hash ASC`,
    ),
    txInclusions: dump(
      "SELECT t.tx_id, b.header_hash, x.tx_cbor FROM tx_inclusions t JOIN landed_blocks b USING (seq) LEFT JOIN tx_bodies x USING (seq, tx_id) ORDER BY t.tx_id ASC",
    ),
    blockDeposits: dump(
      "SELECT event_id, header_hash, deposit_info_cbor FROM block_deposits ORDER BY event_id ASC",
    ),
    blockWithdrawals: dump(
      "SELECT event_id, header_hash, withdrawal_info_cbor FROM block_withdrawals ORDER BY event_id ASC",
    ),
    addressHistory: store.archive
      ? dump(
          "SELECT h.address, h.tx_id, b.header_hash FROM address_history h JOIN landed_blocks b USING (seq) ORDER BY h.address ASC, h.tx_id ASC",
        )
      : [],
  };
};

describe("MgNodeProjectionStore (#1003)", () => {
  it("matches fresh replay bit-for-bit across reorgs, fraud-proof removals, and historical head reads", async () => {
    const dep1Tx = "a1".repeat(32);
    const dep2Tx = "a2".repeat(32);
    const dep3Tx = "a3".repeat(32);
    const dep1Ref = makeOutRef(dep1Tx, 0);
    const dep2Ref = makeOutRef(dep2Tx, 0);
    const dep3Ref = makeOutRef(dep3Tx, 0);

    // Common ancestor block B1: deposit to Alice
    const b1 = await deposit(dep1Tx);
    // Original branch B2: Alice -> Bob, plus deposit 2 to Alice
    const b2 = await buildTestBlock({
      prevHeaderHash: b1.headerHash,
      preLedger: b1.postLedger,
      endTime: 20_000n,
      actions: [
        {
          kind: "tx",
          spend: [dep1Ref],
          recipientBytes: BOB_ADDR_BYTES,
        },
        {
          kind: "deposit",
          outRef: dep2Ref,
          txHashHex: dep2Tx,
          outputIndex: 0,
          addressBytes: ALICE_ADDR_BYTES,
        },
      ],
    });
    const b2BobOutRef = makeOutRef(b2.txIds[0]!, 0);
    // Original branch B3: Bob -> Alice
    const b3 = await buildTestBlock({
      prevHeaderHash: b2.headerHash,
      preLedger: b2.postLedger,
      endTime: 30_000n,
      actions: [
        {
          kind: "tx",
          spend: [b2BobOutRef],
          recipientBytes: ALICE_ADDR_BYTES,
          signer: BOB_KEY,
        },
      ],
    });

    // Alternate fork B2' off B1 (simulating reorg / fraud-proof removal of B2..B3)
    const b2Alt = await buildTestBlock({
      prevHeaderHash: b1.headerHash,
      preLedger: b1.postLedger,
      endTime: 25_000n,
      actions: [
        {
          kind: "deposit",
          outRef: dep3Ref,
          txHashHex: dep3Tx,
          outputIndex: 0,
          addressBytes: BOB_ADDR_BYTES,
        },
      ],
    });

    const chain = new MutableTestChainSource();
    for (const block of [b1, b2, b3, b2Alt]) chain.addBlock(block);

    const dir = mkdtempSync(join(tmpdir(), "mg-node-proj-reorg-"));
    const ledger = openReplicaLedgerStore({ path: join(dir, "ledger.sqlite") });
    const projection = new MgNodeProjectionStore({
      path: join(dir, "projection.sqlite"),
      archive: true,
    });
    const driver = createEagerLandedTipDriver({
      store: ledger.store,
      source: chain.source(),
      handlers: projection.handlers(),
    });

    const genesisConfirmed = {
      headerHash: SDK.GENESIS_HEADER_HASH,
      utxosRoot: EMPTY_LEDGER_ROOT,
      endTimeMs: 0n,
      isFinal: true,
    };

    try {
      // 1. Sync original branch: B1 (safe), B2 (landed), B3 (landed)
      chain.setCanonical({
        tipHeight: 100,
        tipSlot: 1_000,
        confirmed: genesisConfirmed,
        queue: [
          queuedFrom(b1, "safe", 900, 90),
          queuedFrom(b2, "landed", 950, 95),
          queuedFrom(b3, "landed", 990, 99),
        ],
      });
      await abortProjectionWrite(projection, driver, "INSERT");
      const r1 = await driver.sync();
      expect(r1.status).toBe("synced");

      // Verify historical head read (?head=safe) reconstructs B1 state via block_undo
      const aliceAtSafe = projection.querySpendableUtxosByAddress({
        address: ALICE_ADDR,
        limit: 25,
        head: "safe",
      });
      expect(aliceAtSafe.headLevel).toBe("safe");
      expect(aliceAtSafe.rows.map((r) => r.outref.toString("hex"))).toEqual([
        dep1Ref.toString("hex"),
      ]);

      // Verify tip (?head=landed) has B3's output + dep2 for Alice, none for Bob
      const aliceAtTip = projection.querySpendableUtxosByAddress({
        address: ALICE_ADDR,
        limit: 25,
      });
      expect(aliceAtTip.rows).toHaveLength(2);
      const bobAtTip = projection.querySpendableUtxosByAddress({
        address: BOB_ADDR,
        limit: 25,
      });
      expect(bobAtTip.rows).toHaveLength(0);

      // Verify historical outref read via LedgerStore at `safe`
      const safeOutRefs = await projection.querySpendableUtxosByOutRefs({
        outRefs: [dep1Ref, dep2Ref],
        head: "safe",
        ledgerStore: ledger.store,
      });
      expect(safeOutRefs.rows.map((r) => r.outref.toString("hex"))).toEqual([
        dep1Ref.toString("hex"),
      ]);

      // 2. Reorg / fraud-proof removal: drop B2 + B3, replace with B2'
      chain.setCanonical(
        {
          tipHeight: 105,
          tipSlot: 1_050,
          confirmed: genesisConfirmed,
          queue: [
            queuedFrom(b1, "safe", 900, 90),
            queuedFrom(b2Alt, "landed", 1_020, 102),
          ],
        },
        true,
      );
      await abortProjectionWrite(projection, driver, "DELETE");
      const r2 = await driver.sync();
      expect(r2.status).toBe("synced");
      if (r2.status === "synced") {
        expect(r2.rolledBackCount).toBe(2);
        expect(r2.appliedCount).toBe(1);
      }

      // 3. Compare bit-for-bit against a completely fresh replay of [B1, B2']
      const freshLedger = openReplicaLedgerStore({
        path: join(dir, "fresh-ledger.sqlite"),
      });
      const freshProjection = new MgNodeProjectionStore({
        path: join(dir, "fresh-projection.sqlite"),
        archive: true,
      });
      try {
        const freshDriver = createEagerLandedTipDriver({
          store: freshLedger.store,
          source: chain.source(),
          handlers: freshProjection.handlers(),
        });
        expect((await freshDriver.sync()).status).toBe("synced");
        expect(snapshotTables(projection)).toEqual(
          snapshotTables(freshProjection),
        );
      } finally {
        freshProjection.close();
        await freshLedger.close();
      }
    } finally {
      projection.close();
      await ledger.close();
      rmSync(dir, { recursive: true, force: true });
    }
  });

  it.each([false, true])(
    "projects the retained predecessor before cold replay (final=%s)",
    async (isFinal) => {
      const b1 = await deposit("01".repeat(32));
      const b2 = await deposit("02".repeat(32), b1);
      const b3 = await deposit("03".repeat(32), b2);
      // Only B1's ledger is retained. Both later deposits leave B1's output live.
      const chain = new MutableTestChainSource();
      chain.addBlock(b2);
      chain.addBlock(b3);
      chain.setCanonical({
        tipHeight: 100,
        tipSlot: 1_000,
        confirmed: {
          headerHash: b3.headerHash,
          utxosRoot: b3.header.utxosRoot,
          endTimeMs: b3.header.endTime,
          isFinal,
        },
        queue: [],
      });
      const dir = mkdtempSync(join(tmpdir(), "mg-node-cold-"));
      const ledger = openReplicaLedgerStore({
        path: join(dir, "ledger.sqlite"),
      });
      const projection = new MgNodeProjectionStore({ path: ":memory:" });
      try {
        await ledger.store.admit(
          [...b1.postLedger].map(([key, output]) => ({
            outRef: Buffer.from(key, "hex"),
            output,
          })),
          b1.header.utxosRoot,
        );
        const driver = createEagerLandedTipDriver({
          store: ledger.store,
          source: chain.source(),
          handlers: projection.handlers(),
        });
        expect((await driver.sync()).status).toBe("synced");
        const { rows } = projection.querySpendableUtxosByAddress({
          address: ALICE_ADDR,
          limit: 3,
        });
        expect(rows.map((row) => row.outref.toString("hex"))).toEqual([
          ...b3.postLedger.keys(),
        ]);
        expect(projection.headAt("final")?.headerHash).toBe(
          isFinal ? b3.headerHash : undefined,
        );
        expect(
          projection.db
            .prepare("SELECT seq FROM block_undo ORDER BY seq")
            .all(),
        ).toEqual(isFinal ? [{ seq: 2 }] : [{ seq: 1 }, { seq: 2 }]);
      } finally {
        projection.close();
        await ledger.close();
        rmSync(dir, { recursive: true, force: true });
      }
    },
  );

  it("bounds transactions, retained_da_blobs, and block_undo past retention/finality", async () => {
    const dep1Tx = "b1".repeat(32);
    const dep1Ref = makeOutRef(dep1Tx, 0);
    const b1 = await deposit(dep1Tx);
    const b2 = await buildTestBlock({
      prevHeaderHash: b1.headerHash,
      preLedger: b1.postLedger,
      endTime: 20_000n,
      actions: [{ kind: "tx", spend: [dep1Ref] }],
    });
    const b2OutRef = makeOutRef(b2.txIds[0]!, 0);
    const b3 = await buildTestBlock({
      prevHeaderHash: b2.headerHash,
      preLedger: b2.postLedger,
      endTime: 30_000n,
      actions: [{ kind: "tx", spend: [b2OutRef] }],
    });

    const chain = new MutableTestChainSource();
    for (const block of [b1, b2, b3]) chain.addBlock(block);

    const dir = mkdtempSync(join(tmpdir(), "mg-node-proj-ret-"));
    const ledger = openReplicaLedgerStore({ path: join(dir, "ledger.sqlite") });
    const projection = new MgNodeProjectionStore({
      path: join(dir, "projection.sqlite"),
      retainedDaPayloadBlocks: 1,
      blockMaturityMs: 5_000,
    });
    const driver = createEagerLandedTipDriver({
      store: ledger.store,
      source: chain.source(),
      handlers: projection.handlers(),
    });

    try {
      chain.setCanonical({
        tipHeight: 100,
        tipSlot: 1_000,
        confirmed: {
          headerHash: SDK.GENESIS_HEADER_HASH,
          utxosRoot: EMPTY_LEDGER_ROOT,
          endTimeMs: 0n,
          isFinal: true,
        },
        queue: [
          queuedFrom(b1, "safe", 900, 90),
          queuedFrom(b2, "landed", 950, 95),
          queuedFrom(b3, "landed", 990, 99),
        ],
      });
      await driver.sync();

      // B1's deposit and B2's DA are pruned. No block is final: no tx is.
      expect(
        projection.queryDepositProjection(
          Buffer.from(b1.depositEventIds[0]!, "hex"),
        ),
      ).toBeUndefined();
      expect(
        projection.queryTxByHash(Buffer.from(b2.txIds[0]!, "hex"))?.txCbor,
      ).toBeDefined();
      expect(
        projection.queryTxByHash(Buffer.from(b3.txIds[0]!, "hex"))?.txCbor,
      ).toBeDefined();
      expect(
        projection.queryRetainedManifest(Buffer.from(b2.headerHash, "hex")),
      ).toBeUndefined();
      expect(
        projection.queryRetainedManifest(Buffer.from(b3.headerHash, "hex")),
      ).toBeDefined();

      const [pruned] = splitDaBlockBytes(b2.payloadEnvelopeCbor);
      expect(projection.queryRetainedBlob(daBlobId(pruned!))).toBeUndefined();
      for (const blob of splitDaBlockBytes(b3.payloadEnvelopeCbor)) {
        expect(projection.queryRetainedBlob(daBlobId(blob))?.equals(blob)).toBe(
          true,
        );
      }

      // Anchor head-level honesty: a merged-only snapshot anchor must not report as final
      const mergedOnlyProj = new MgNodeProjectionStore({ path: ":memory:" });
      try {
        await mergedOnlyProj.applySnapshotBootstrap({
          headerHash: b1.headerHash,
          utxosRoot: b1.header.utxosRoot,
          headLevel: "merged",
          ledger: await ledger.store.at(b1.header.utxosRoot),
        });
        expect(mergedOnlyProj.headAt("merged")?.headerHash).toBe(b1.headerHash);
        expect(mergedOnlyProj.headAt("final")).toBeUndefined();
        mergedOnlyProj.applyHeadLevelChanges([
          { headerHash: b1.headerHash, headLevel: "final" },
        ]);
        expect(mergedOnlyProj.persistedChain()[0]?.headLevel).toBe("final");
      } finally {
        mergedOnlyProj.close();
      }

      // B3 is merged but remains reversible. Only B2 and earlier are final.
      chain.setCanonical({
        tipHeight: 5_000,
        tipSlot: 50_000,
        confirmed: {
          headerHash: b3.headerHash,
          utxosRoot: b3.header.utxosRoot,
          endTimeMs: b3.header.endTime,
          isFinal: false,
        },
        finalAnchor: {
          headerHash: b2.headerHash,
          utxosRoot: b2.header.utxosRoot,
        },
        queue: [],
      });
      await abortProjectionWrite(projection, driver, "UPDATE OF head_level");
      await driver.sync();
      expect(projection.headAt("final")?.headerHash).toBe(b2.headerHash);
      expect(projection.headAt("merged")?.headerHash).toBe(b3.headerHash);
      expect(projection.persistedChain()).toEqual(driver.chain());
      const undoCount = (
        projection.db.prepare("SELECT COUNT(*) AS c FROM block_undo").get() as {
          c: number;
        }
      ).c;
      expect(undoCount).toBe(2); // only B2 (final anchor) + B3 remain; B1 pruned
      // B2 is final: its body is gone, but not the record that it is final.
      expect(
        projection.queryTxByHash(Buffer.from(b2.txIds[0]!, "hex")),
      ).toMatchObject({ headLevel: "final", txCbor: undefined });
      expect(
        projection.queryTxByHash(Buffer.from(b3.txIds[0]!, "hex"))?.txCbor,
      ).toBeDefined();

      // The merge of B3 rolls back without removing B3 from the live queue.
      // Its transactions remain visible, but the merged head must return to B2.
      chain.setCanonical(
        {
          tipHeight: 4_999,
          tipSlot: 49_990,
          confirmed: {
            headerHash: b2.headerHash,
            utxosRoot: b2.header.utxosRoot,
            endTimeMs: b2.header.endTime,
            isFinal: true,
          },
          queue: [queuedFrom(b3, "safe", 990, 99)],
        },
        true,
      );
      await driver.sync();
      expect(projection.headAt("merged")?.headerHash).toBe(b2.headerHash);
      expect(projection.headAt("safe")?.headerHash).toBe(b3.headerHash);
      expect(projection.tip()?.headLevel).toBe("safe");
    } finally {
      projection.close();
      await ledger.close();
      rmSync(dir, { recursive: true, force: true });
    }
  });
});
