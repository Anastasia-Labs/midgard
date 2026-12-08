import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { DatabaseSync } from "node:sqlite";

import {
  computeMmrRoot,
  EMPTY_MERKLE_TREE_ROOT,
  mmrVerifyEventBlockProof,
  parseEventBlockProofJson,
} from "@al-ft/midgard-core/mmr";
import * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import { MgNodeProjectionStore } from "../src/projection/store.js";

describe("mg-node projection SQLite v1 schema upgrade", () => {
  it("migrates legacy v1 landed_blocks rows and serves verified MMR proofs for merged blocks", () => {
    const dir = mkdtempSync(join(tmpdir(), "mg-node-v1-upgrade-"));
    const dbPath = join(dir, "projection.sqlite");
    try {
      const legacyHeaderHex = "aa".repeat(28);
      const legacyWithdrawalsRootHex = "bb".repeat(32);
      const legacy = new DatabaseSync(dbPath);
      legacy.exec(`
        CREATE TABLE projection_meta (
          key TEXT PRIMARY KEY,
          value TEXT NOT NULL
        );
        CREATE TABLE landed_blocks (
          header_hash BLOB PRIMARY KEY,
          parent_hash BLOB NOT NULL,
          utxos_root BLOB NOT NULL,
          start_time_ms INTEGER NOT NULL,
          end_time_ms INTEGER NOT NULL,
          block_time_ms INTEGER NOT NULL,
          l2_transaction_count INTEGER NOT NULL,
          deposit_count INTEGER NOT NULL,
          withdrawal_count INTEGER NOT NULL,
          forced_transaction_count INTEGER NOT NULL,
          total_event_count INTEGER NOT NULL,
          head_level TEXT NOT NULL,
          head_rank INTEGER NOT NULL,
          seq INTEGER NOT NULL,
          withdrawals_root BLOB NOT NULL DEFAULT X''
        );
        CREATE TABLE block_deposits (
          event_id BLOB PRIMARY KEY,
          header_hash BLOB NOT NULL,
          seq INTEGER NOT NULL
        );
      `);
      legacy
        .prepare("INSERT INTO projection_meta (key, value) VALUES (?, ?)")
        .run("anchor_header_hash", SDK.GENESIS_HEADER_HASH);
      legacy
        .prepare("INSERT INTO projection_meta (key, value) VALUES (?, ?)")
        .run("anchor_utxos_root", EMPTY_MERKLE_TREE_ROOT);
      legacy
        .prepare("INSERT INTO projection_meta (key, value) VALUES (?, ?)")
        .run("anchor_head_level", "final");
      legacy
        .prepare(
          `INSERT INTO landed_blocks (
            header_hash, parent_hash, utxos_root, start_time_ms, end_time_ms,
            block_time_ms, l2_transaction_count, deposit_count, withdrawal_count,
            forced_transaction_count, total_event_count, head_level, head_rank,
            seq, withdrawals_root
          ) VALUES (?, ?, ?, 0, 1000, 1000, 0, 0, 1, 0, 1, 'merged', 2, 1, ?)`,
        )
        .run(
          Buffer.from(legacyHeaderHex, "hex"),
          Buffer.from(SDK.GENESIS_HEADER_HASH, "hex"),
          Buffer.from(EMPTY_MERKLE_TREE_ROOT, "hex"),
          Buffer.from(legacyWithdrawalsRootHex, "hex"),
        );
      legacy.close();

      const upgraded = new MgNodeProjectionStore({ path: dbPath });
      expect(
        upgraded.queryDepositProjection(Buffer.alloc(32, 1)),
      ).toBeUndefined();
      // Migrated row has empty `forced_transactions_root` + `forced_transaction_count = 0`,
      // which falls back to EMPTY_MERKLE_TREE_ROOT and produces a valid MMR proof.
      const proofJson = upgraded.queryMergedEventBlockProof(legacyHeaderHex);
      expect(proofJson).not.toBeNull();
      const proof = parseEventBlockProofJson(proofJson);
      expect(proof.withdrawalsRoot).toBe(legacyWithdrawalsRootHex);
      expect(proof.forcedTransactionsRoot).toBe(EMPTY_MERKLE_TREE_ROOT);
      const expectedRoot = computeMmrRoot([
        {
          withdrawalsRoot: legacyWithdrawalsRootHex,
          forcedTransactionsRoot: EMPTY_MERKLE_TREE_ROOT,
        },
      ]);
      expect(mmrVerifyEventBlockProof(expectedRoot, proof)).toBe(true);
      upgraded.close();
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });
});
