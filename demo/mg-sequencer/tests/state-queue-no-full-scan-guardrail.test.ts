import { readdirSync, readFileSync, statSync } from "node:fs";
import { dirname, join, relative, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import type { FactStore, SqlTx } from "@al-ft/midgard-l1-follower";
import { afterAll, afterEach, describe, expect, it } from "vitest";

import { readStateQueueInspectSummaryIn } from "../src/l1-state-queue/landed.js";
import { stateQueueProjection } from "../src/l1-state-queue/projection.js";
import {
  STATE_QUEUE_HEALTH_TABLE,
  STATE_QUEUE_OUTPUTS_TABLE,
} from "../src/l1-state-queue/schema.js";
import { storeOpener, testDatabases } from "./helpers/l1-events-store.js";
import {
  GENESIS_HASH,
  QUEUE_ADDRESS,
  ROOT_ASSET,
  rootDatum,
  SIM_QUEUE_CONFIG,
} from "./helpers/state-queue-sim.fixtures.js";

const moduleDir = dirname(fileURLToPath(import.meta.url));
const demoRoot = resolve(moduleDir, "../..");

/**
 * Per-pattern allowlist for legacy test/diagnostic SDK definitions & re-exports.
 * Production callers must never reference these unbounded state-queue scan APIs.
 */
const LEGACY_STATE_QUEUE_SCAN_FILES = new Set([
  "midgard-sdk/src/state-queue.ts",
  "midgard-sdk/src/state-queue.update-latest-blocks-datum-and-get-the-new-header-program.ts",
]);

const LEGACY_DIRECTORY_SNAPSHOT_FILES = new Set([
  "midgard-sdk/src/operator-lifecycle/directory.ts",
]);

const SCANNED_PACKAGES = [
  "midgard-sdk",
  "mg-sequencer",
  "mg-challenger",
  "midgard-fault-proofs",
] as const;

const stripComments = (source: string): string =>
  source
    .replace(/\/\*[\s\S]*?\*\//gu, "")
    .replace(/(^|[^:\\])\/\/[^\n]*/gu, "$1");

const collectTsFiles = (dir: string, out: string[]): void => {
  for (const entry of readdirSync(dir)) {
    const full = join(dir, entry);
    const st = statSync(full);
    if (st.isDirectory()) collectTsFiles(full, out);
    else if (entry.endsWith(".ts") || entry.endsWith(".mts")) out.push(full);
  }
};

const databases = testDatabases();
const opened: FactStore[] = [];
afterEach(async () => {
  await Promise.all(opened.splice(0).map((store) => store.close()));
});
afterAll(async () => {
  await databases.dropAll();
});

describe("StateQueue unbounded L1 scan guardrails", () => {
  it("forbids unbounded state-queue L1 scans and full-scan helpers in production src/", () => {
    const violations: string[] = [];
    const forbiddenPatterns: readonly Readonly<{
      label: string;
      regex: RegExp;
      allowedFiles: ReadonlySet<string>;
    }>[] = [
      {
        label: "fetchSortedStateQueueUTxOs",
        regex: /\bfetchSortedStateQueueUTxOs(?:Program)?\b/u,
        allowedFiles: LEGACY_STATE_QUEUE_SCAN_FILES,
      },
      {
        label: "fetchLatestCommittedBlock",
        regex: /\bfetchLatestCommittedBlock(?:Program)?\b/u,
        allowedFiles: LEGACY_STATE_QUEUE_SCAN_FILES,
      },
      {
        label: "fetchOperatorDirectorySnapshotProgram",
        regex: /\bfetchOperatorDirectorySnapshotProgram\b/u,
        allowedFiles: LEGACY_DIRECTORY_SNAPSHOT_FILES,
      },
      {
        label: "utxosAt(stateQueueAddress)",
        regex: /\butxosAt\s*\(\s*[^)]*(?:stateQueue|state_queue)[^)]*\)/iu,
        allowedFiles: LEGACY_STATE_QUEUE_SCAN_FILES,
      },
      {
        label: "utxosAtByNFTPolicyId(...stateQueue...)",
        regex:
          /\butxosAtByNFTPolicyId\s*\(\s*[^)]*(?:stateQueue|state_queue)[^)]*\)/iu,
        allowedFiles: LEGACY_STATE_QUEUE_SCAN_FILES,
      },
      {
        label: "utxosAtWithPolicy(...stateQueue...)",
        regex:
          /\butxosAtWithPolicy\s*\(\s*[^)]*(?:stateQueue|state_queue)[^)]*\)/iu,
        allowedFiles: LEGACY_STATE_QUEUE_SCAN_FILES,
      },
    ];

    for (const pkg of SCANNED_PACKAGES) {
      const srcDir = join(demoRoot, pkg, "src");
      const files: string[] = [];
      collectTsFiles(srcDir, files);
      for (const file of files) {
        const rel = relative(demoRoot, file).replace(/\\/gu, "/");
        const stripped = stripComments(readFileSync(file, "utf8"));
        for (const { label, regex, allowedFiles } of forbiddenPatterns) {
          if (allowedFiles.has(rel)) continue;
          if (regex.test(stripped)) {
            violations.push(`${rel}: forbidden ${label}`);
          }
        }
      }
    }

    expect(violations).toEqual([]);
  });

  it("reads 30,000-block inspect summary from indexed follower tables in O(1) queries without bulk row hydration", async () => {
    const open = storeOpener("sqlite", databases);
    const store = await open([stateQueueProjection(SIM_QUEUE_CONFIG)], 10);
    opened.push(store);

    const seedPoint = { slot: 100, hash: Buffer.alloc(32, 0x10) };
    await store.initialize({ point: seedPoint, height: 10 });
    const rootTxHash = Buffer.alloc(32, 0x01);
    const firstHeaderHash = "11".repeat(28);
    await store.insertSeedOutputs(seedPoint, [
      {
        outRef: { txHash: rootTxHash, index: 0 },
        output: {
          address: QUEUE_ADDRESS,
          paymentCredential: null,
          stakeCredential: null,
          lovelace: 3_000_000n,
          assets: new Map([
            [SIM_QUEUE_CONFIG.policyId, new Map([[ROOT_ASSET, 1n]])],
          ]),
          datumHash: null,
          datum: rootDatum(GENESIS_HASH, firstHeaderHash),
          scriptRef: null,
        },
      },
    ]);

    // Bulk-insert 30,000 unmerged projected block rows (including 2 challenged and 1 fraudulent).
    const BLOCK_COUNT = 30_000;
    await store.transaction("write", async (tx) => {
      const BATCH = 500;
      for (let start = 0; start < BLOCK_COUNT; start += BATCH) {
        const end = Math.min(start + BATCH, BLOCK_COUNT);
        const placeholders: string[] = [];
        const params: (Buffer | string | number | null)[] = [];
        for (let i = start; i < end; i += 1) {
          const txHash = Buffer.alloc(32);
          txHash.writeUInt32BE(i + 2, 28);
          const headerHex = i.toString(16).padStart(56, "0");
          const nextHex =
            i + 1 < BLOCK_COUNT ? (i + 1).toString(16).padStart(56, "0") : null;
          const daStatus =
            i === 10 || i === 25_000 ? `Challenged:${"aa".repeat(32)}` : null;
          const provenFraud = i === 15_000 ? "ff".repeat(32) : null;
          placeholders.push(
            "(?, 0, 'node', ?, ?, ?, ?, 1000, 1000, ?, ?, NULL, NULL, NULL, NULL, NULL, NULL, '[]', 0, 100, NULL)",
          );
          params.push(
            txHash,
            `00${headerHex}`,
            headerHex,
            nextHex,
            Buffer.from(headerHex, "hex"),
            daStatus,
            provenFraud,
          );
        }
        await tx.query(
          `INSERT INTO ${STATE_QUEUE_OUTPUTS_TABLE} (
            tx_hash, output_index, kind, asset_name, node_key, next_key,
            header_hash, end_time_ms, block_time_ms, da_status, proven_fraud,
            utxos_root, prev_utxos_root, withdrawals_root, forced_transactions_root,
            event_blocks_count, mmr_root, problems, created_tx_index,
            from_slot, to_slot
          ) VALUES ${placeholders.join(", ")}`,
          params,
        );
      }
      await tx.query(
        `UPDATE ${STATE_QUEUE_HEALTH_TABLE}
         SET healthy = ?, reason = NULL, detail = NULL, node_count = ?, policy_output_count = ?
         WHERE to_slot IS NULL`,
        [store.dialect.bool(true), BLOCK_COUNT, BLOCK_COUNT + 1],
      );
    });

    let queryCount = 0;
    let totalRowsReturned = 0;
    const summary = await store.transaction("read", (tx) => {
      const countingTx: SqlTx = {
        query: async (sql, params) => {
          queryCount += 1;
          const rows = await tx.query(sql, params);
          totalRowsReturned += rows.length;
          return rows;
        },
        exec: (sql) => tx.exec(sql),
      };
      return readStateQueueInspectSummaryIn(countingTx, store.dialect);
    });

    expect(summary.kind).toBe("ok");
    if (summary.kind !== "ok") return;
    expect(summary.healthy).toBe(true);
    expect(summary.rootLovelace).toBe(3_000_000n);
    expect(summary.totalNodes).toBe(BLOCK_COUNT + 1);
    expect(summary.unmergedBlockCount).toBe(BLOCK_COUNT);
    expect(summary.challengedBlockCount).toBe(2);
    expect(summary.fraudulentBlockCount).toBe(1);
    // O(1) indexed reads regardless of the 30,000 queued blocks:
    // view + health + root + challenged count + fraudulent count + root hydration.
    expect(queryCount).toBeGreaterThan(0);
    expect(queryCount).toBeLessThanOrEqual(8);
    expect(totalRowsReturned).toBeLessThanOrEqual(queryCount);
  });
});
