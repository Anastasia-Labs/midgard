import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core/codec";
import { EMPTY_LEDGER_ROOT } from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  createEagerLandedTipDriver,
  openReplicaLedgerStore,
} from "@al-ft/midgard-replica";
import * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import { MgNodeProjectionStore } from "../src/projection/store.js";
import {
  ALICE_ADDR,
  ALICE_ADDR_BYTES,
  BOB_ADDR,
  BOB_ADDR_BYTES,
  BOB_KEY,
  buildTestBlock,
  MutableTestChainSource,
  queuedFrom,
} from "./support/chain-fixture.js";

const makeOutRef = (txHashHex: string, outputIndex = 0): Buffer =>
  encodeMidgardSpendInputItem({
    txId: Buffer.from(txHashHex, "hex"),
    outputIndex,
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
      "SELECT outref, address, tx_id, output_cbor, source_event_id FROM live_utxos ORDER BY outref ASC",
    ),
    landedBlocks: dump(
      `SELECT header_hash, parent_hash, utxos_root, start_time_ms, end_time_ms,
         block_time_ms, l2_transaction_count, deposit_count, withdrawal_count,
         forced_transaction_count, total_event_count, head_level
       FROM landed_blocks ORDER BY end_time_ms ASC, header_hash ASC`,
    ),
    txInclusions: dump(
      "SELECT tx_id, header_hash, tx_cbor FROM tx_inclusions ORDER BY tx_id ASC",
    ),
    blockDeposits: dump(
      "SELECT event_id, header_hash FROM block_deposits ORDER BY event_id ASC",
    ),
    addressHistory: store.indexHistory
      ? dump(
          "SELECT address, tx_id, header_hash FROM address_history ORDER BY address ASC, tx_id ASC",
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
    const b1 = await buildTestBlock({
      prevHeaderHash: SDK.GENESIS_HEADER_HASH,
      preLedger: new Map(),
      endTime: 10_000n,
      actions: [
        {
          kind: "deposit",
          outRef: dep1Ref,
          txHashHex: dep1Tx,
          outputIndex: 0,
          addressBytes: ALICE_ADDR_BYTES,
        },
      ],
    });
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
      indexHistory: true,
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
        indexHistory: true,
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

  it("bounds tx_inclusions, retained_da_payloads, and block_undo past retention/finality", async () => {
    const dep1Tx = "b1".repeat(32);
    const dep1Ref = makeOutRef(dep1Tx, 0);
    const b1 = await buildTestBlock({
      prevHeaderHash: SDK.GENESIS_HEADER_HASH,
      preLedger: new Map(),
      endTime: 10_000n,
      actions: [
        {
          kind: "deposit",
          outRef: dep1Ref,
          txHashHex: dep1Tx,
          outputIndex: 0,
        },
      ],
    });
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
      txRetentionBlocks: 1,
      retainedDaPayloadBlocks: 1,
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

      // Retention = 1 block: B1 deposit & B2 tx/DA pruned, B3 tx/DA retained
      expect(
        projection.queryDepositProjection(
          Buffer.from(b1.depositEventIds[0]!, "hex"),
        ),
      ).toBeUndefined();
      expect(
        projection.queryTxByHash(Buffer.from(b2.txIds[0]!, "hex")),
      ).toBeUndefined();
      expect(
        projection.queryTxByHash(Buffer.from(b3.txIds[0]!, "hex")),
      ).toBeDefined();
      expect(
        projection.queryRetainedDaPayload(Buffer.from(b2.headerHash, "hex")),
      ).toBeUndefined();
      expect(
        projection.queryRetainedDaPayload(Buffer.from(b3.headerHash, "hex")),
      ).toBeDefined();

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
      } finally {
        mergedOnlyProj.close();
      }

      // Promote B2 to final -> B1's block_undo is pruned
      chain.setCanonical({
        tipHeight: 5_000,
        tipSlot: 50_000,
        confirmed: {
          headerHash: b2.headerHash,
          utxosRoot: b2.header.utxosRoot,
          endTimeMs: b2.header.endTime,
          isFinal: true,
        },
        queue: [queuedFrom(b3, "safe", 990, 99)],
      });
      await driver.sync();
      const undoCount = (
        projection.db.prepare("SELECT COUNT(*) AS c FROM block_undo").get() as {
          c: number;
        }
      ).c;
      expect(undoCount).toBe(2); // only B2 (final anchor) + B3 remain; B1 pruned
    } finally {
      projection.close();
      await ledger.close();
      rmSync(dir, { recursive: true, force: true });
    }
  });

  it("verifies EXPLAIN QUERY PLAN uses indexes (zero table scans) on all public read paths", () => {
    const projection = new MgNodeProjectionStore({
      path: ":memory:",
      indexHistory: true,
    });
    const planDetails = (sql: string): string =>
      (
        projection.db.prepare(`EXPLAIN QUERY PLAN ${sql}`).all() as {
          detail: string;
        }[]
      )
        .map((row) => row.detail)
        .join(" | ");

    try {
      const addrPlan = planDetails(
        "SELECT outref, output_cbor FROM live_utxos WHERE address = 'addr' AND outref > X'' ORDER BY outref ASC LIMIT 26",
      );
      expect(addrPlan).toContain("USING INDEX idx_live_utxos_address_outref");
      expect(addrPlan).not.toContain("SCAN live_utxos");

      const outRefPlan = planDetails(
        "SELECT outref, output_cbor FROM live_utxos WHERE outref = X'00'",
      );
      expect(outRefPlan).toContain("SEARCH live_utxos USING INDEX");
      expect(outRefPlan).not.toContain("SCAN live_utxos");

      const blocksPlan = planDetails(
        "SELECT * FROM landed_blocks WHERE head_rank >= 0 AND (end_time_ms, header_hash) < (100, X'00') ORDER BY end_time_ms DESC, header_hash DESC LIMIT 26",
      );
      expect(blocksPlan).toContain(
        "USING INDEX idx_landed_blocks_end_time_hash",
      );
      expect(blocksPlan).not.toContain("SCAN landed_blocks");

      const blockTxsPlan = planDetails(
        "SELECT tx_id FROM tx_inclusions WHERE header_hash = X'00' AND tx_id > X'' ORDER BY tx_id ASC LIMIT 26",
      );
      expect(blockTxsPlan).toContain(
        "USING COVERING INDEX idx_tx_inclusions_header_tx",
      );
      expect(blockTxsPlan).not.toContain("SCAN tx_inclusions");

      const historyPlan = planDetails(
        "SELECT h.tx_id, t.tx_cbor FROM address_history h JOIN tx_inclusions t ON t.tx_id = h.tx_id WHERE h.address = 'addr' AND h.tx_id > X'' ORDER BY h.tx_id ASC LIMIT 26",
      );
      expect(historyPlan).toContain("SEARCH h USING COVERING INDEX");
      expect(historyPlan).not.toContain("SCAN h");
    } finally {
      projection.close();
    }
  });
});
