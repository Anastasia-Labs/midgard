/**
 * The node's state-queue S3 derivation.
 *
 * Each state-queue output at `config.address` carrying `config.policyId` is
 * decoded once when it enters the facts (via `apply` or `seed`) into
 * `node_l1_state_queue_outputs`. On standard healthy transitions (append,
 * merge, in-place datum update, single-node removal), topology health in
 * `node_l1_state_queue_health` is updated in O(1); all other transitions
 * (init, unhealthy states, healing, seeding) run `walkLinkedQueue` over the
 * lightweight `(tx_hash, output_index, kind, node_key, next_key)` projection
 * rows without reading `l1_outputs` or decoding CBOR.
 */
import {
  type DerivationHook,
  type Dialect,
  type OutputSummary,
  type OutRef,
  type SeedOutput,
  type SqlRow,
  type SqlTx,
  type SqlValue,
} from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";

import type { StateQueueProjectionConfig } from "./config.js";
import {
  computeHealthFromTableIn,
  orderedSplice,
  type QueueHealthState,
  type QueueOutputKind,
  readCurrentHealthIn,
  type TopologyDeltaRow,
  tryIncrementalHealthIn,
  writeHealthIn,
} from "./derive.health.js";
import { readConfirmedMmrPeaksIn } from "./landed.js";
import {
  CONFIRMED_MMR_LEAVES_TABLE,
  CONFIRMED_MMR_PEAKS_TABLE,
  STATE_QUEUE_HEALTH_TABLE,
  STATE_QUEUE_OUTPUTS_TABLE,
} from "./schema.js";

export {
  computeHealthFromTableIn,
  type QueueHealthState,
} from "./derive.health.js";

const EVEN_HEX = /^(?:[0-9a-f]{2})+$/iu;
const SPENT_CHUNK = 512;

type DecodedQueueRow = Readonly<{
  txHash: Buffer;
  outputIndex: number;
  kind: QueueOutputKind;
  assetName: string | null;
  nodeKey: string | null;
  nextKey: string | null;
  headerHash: Buffer | null;
  endTimeMs: bigint | null;
  blockTimeMs: bigint | null;
  daStatus: string | null;
  provenFraud: string | null;
  utxosRoot: string | null;
  prevUtxosRoot: string | null;
  withdrawalsRoot: string | null;
  forcedTransactionsRoot: string | null;
  eventBlocksCount: bigint | null;
  mmrRoot: string | null;
  problems: string;
  createdTxIndex: number | null;
  fromSlot: number;
}>;

type SpentQueueRow = TopologyDeltaRow &
  Readonly<{
    headerHash: Buffer | null;
    withdrawalsRoot: string | null;
    forcedTransactionsRoot: string | null;
    eventBlocksCount: bigint | null;
  }>;

const asBufferOrNull = (value: unknown): Buffer | null =>
  value == null
    ? null
    : Buffer.isBuffer(value)
      ? value
      : Buffer.from(value as Uint8Array);

const asBigIntOrNull = (value: unknown): bigint | null =>
  value == null ? null : BigInt(value as string | number | bigint);

const decodeQueueRow = (
  outRef: OutRef,
  output: OutputSummary,
  address: Buffer,
  policyId: string,
  fromSlot: number,
  createdTxIndex: number | null,
): DecodedQueueRow | null => {
  if (!output.address.equals(address)) return null;
  const decoded = SDKStateQueue.decodeStateQueueOutput(output, policyId);
  if (decoded === null) return null;
  if (
    decoded.kind === "invalid" ||
    decoded.datum === null ||
    decoded.assetName === null
  ) {
    return {
      txHash: outRef.txHash,
      outputIndex: outRef.index,
      kind: "invalid",
      assetName: decoded.assetName,
      nodeKey: null,
      nextKey: null,
      headerHash: null,
      endTimeMs: null,
      blockTimeMs: null,
      daStatus: null,
      provenFraud: null,
      utxosRoot: null,
      prevUtxosRoot: null,
      withdrawalsRoot: null,
      forcedTransactionsRoot: null,
      eventBlocksCount: null,
      mmrRoot: null,
      problems: JSON.stringify(decoded.problems),
      createdTxIndex,
      fromSlot,
    };
  }
  const headerHash =
    decoded.headerHash !== null && EVEN_HEX.test(decoded.headerHash)
      ? Buffer.from(decoded.headerHash, "hex")
      : null;
  return {
    txHash: outRef.txHash,
    outputIndex: outRef.index,
    kind: decoded.kind,
    assetName: decoded.assetName,
    nodeKey: decoded.nodeKey,
    nextKey: decoded.nextKey,
    headerHash,
    endTimeMs: decoded.endTimeMs,
    blockTimeMs: decoded.blockTimeMs,
    daStatus: decoded.daStatus,
    provenFraud: decoded.provenFraud,
    utxosRoot: decoded.utxosRoot,
    prevUtxosRoot: decoded.prevUtxosRoot,
    withdrawalsRoot: decoded.withdrawalsRoot,
    forcedTransactionsRoot: decoded.forcedTransactionsRoot,
    eventBlocksCount: decoded.eventBlocksCount,
    mmrRoot: decoded.mmrRoot,
    problems: JSON.stringify(decoded.problems),
    createdTxIndex,
    fromSlot,
  };
};

const insertQueueRowsIn = async (
  tx: SqlTx,
  rows: readonly DecodedQueueRow[],
): Promise<void> => {
  if (rows.length === 0) return;
  const CHUNK = 100;
  for (let start = 0; start < rows.length; start += CHUNK) {
    const chunk = rows.slice(start, start + CHUNK);
    const placeholders = chunk
      .map(
        () =>
          "(?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, NULL)",
      )
      .join(", ");
    const params: SqlValue[] = [];
    for (const row of chunk) {
      params.push(
        row.txHash,
        row.outputIndex,
        row.kind,
        row.assetName,
        row.nodeKey,
        row.nextKey,
        row.headerHash,
        row.endTimeMs === null ? null : row.endTimeMs.toString(),
        row.blockTimeMs === null ? null : row.blockTimeMs.toString(),
        row.daStatus,
        row.provenFraud,
        row.utxosRoot,
        row.prevUtxosRoot,
        row.withdrawalsRoot,
        row.forcedTransactionsRoot,
        row.eventBlocksCount === null ? null : row.eventBlocksCount.toString(),
        row.mmrRoot,
        row.problems,
        row.createdTxIndex,
        row.fromSlot,
      );
    }
    await tx.query(
      `INSERT INTO ${STATE_QUEUE_OUTPUTS_TABLE} (
        tx_hash, output_index, kind, asset_name, node_key, next_key,
        header_hash, end_time_ms, block_time_ms, da_status, proven_fraud,
        utxos_root, prev_utxos_root, withdrawals_root, forced_transactions_root,
        event_blocks_count, mmr_root, problems, created_tx_index,
        from_slot, to_slot
      ) VALUES ${placeholders}`,
      params,
    );
  }
};

const closeSpentQueueRowsIn = async (
  tx: SqlTx,
  dialect: Dialect,
  slot: number,
  spent: readonly OutRef[],
): Promise<SpentQueueRow[]> => {
  if (spent.length === 0) return [];
  const parse = (rows: readonly SqlRow[]): SpentQueueRow[] =>
    rows.map((row) => ({
      kind: row.kind as QueueOutputKind,
      nodeKey: row.node_key == null ? null : (row.node_key as string),
      nextKey: row.next_key == null ? null : (row.next_key as string),
      headerHash: asBufferOrNull(row.header_hash),
      withdrawalsRoot:
        row.withdrawals_root == null ? null : (row.withdrawals_root as string),
      forcedTransactionsRoot:
        row.forced_transactions_root == null
          ? null
          : (row.forced_transactions_root as string),
      eventBlocksCount: asBigIntOrNull(row.event_blocks_count),
    }));

  if (dialect.name === "postgres") {
    const rows = await tx.query(
      `UPDATE ${STATE_QUEUE_OUTPUTS_TABLE} AS q
       SET to_slot = ?
       FROM unnest(?::bytea[], ?::integer[]) AS v(tx_hash, output_index)
       WHERE q.tx_hash = v.tx_hash
         AND q.output_index = v.output_index
         AND q.to_slot IS NULL
       RETURNING q.kind, q.node_key, q.next_key, q.header_hash,
         q.withdrawals_root, q.forced_transactions_root, q.event_blocks_count`,
      [
        slot,
        spent.map((outRef) => outRef.txHash),
        spent.map((outRef) => outRef.index),
      ],
    );
    return parse(rows);
  }

  const closed: SpentQueueRow[] = [];
  for (let start = 0; start < spent.length; start += SPENT_CHUNK) {
    const chunk = spent.slice(start, start + SPENT_CHUNK);
    const clause = chunk
      .map(() => "(tx_hash = ? AND output_index = ?)")
      .join(" OR ");
    const params: SqlValue[] = [slot];
    for (const outRef of chunk) params.push(outRef.txHash, outRef.index);
    const rows = await tx.query(
      `UPDATE ${STATE_QUEUE_OUTPUTS_TABLE}
       SET to_slot = ?
       WHERE to_slot IS NULL AND (${clause})
       RETURNING kind, node_key, next_key, header_hash,
         withdrawals_root, forced_transactions_root, event_blocks_count`,
      params,
    );
    closed.push(...parse(rows));
  }
  return closed;
};

const insertConfirmedMmrLeafIn = async (
  tx: SqlTx,
  leaf: Readonly<{
    leafIndex: number;
    headerHash: Buffer;
    withdrawalsRoot: string;
    forcedTransactionsRoot: string;
    fromSlot: number;
  }>,
): Promise<void> => {
  await tx.query(
    `INSERT INTO ${CONFIRMED_MMR_LEAVES_TABLE} (
      leaf_index, header_hash, withdrawals_root, forced_transactions_root, from_slot
    ) VALUES (?, ?, ?, ?, ?)`,
    [
      leaf.leafIndex,
      leaf.headerHash,
      leaf.withdrawalsRoot,
      leaf.forcedTransactionsRoot,
      leaf.fromSlot,
    ],
  );
};

const appendConfirmedMmrPeakIn = async (
  tx: SqlTx,
  leaf: Readonly<{
    expectedCount: bigint;
    withdrawalsRoot: string;
    forcedTransactionsRoot: string;
    fromSlot: number;
  }>,
): Promise<void> => {
  const current = await readConfirmedMmrPeaksIn(tx);
  if (current.eventBlocksCount !== leaf.expectedCount) return;
  const advanced = SDK.advanceMmrPeaks(current, {
    withdrawalsRoot: leaf.withdrawalsRoot,
    forcedTransactionsRoot: leaf.forcedTransactionsRoot,
  });
  if (advanced.carryCount > 0) {
    await tx.query(
      `UPDATE ${CONFIRMED_MMR_PEAKS_TABLE}
       SET to_slot = ?
       WHERE to_slot IS NULL AND peak_height < ?`,
      [leaf.fromSlot, advanced.carryCount],
    );
  }
  await tx.query(
    `INSERT INTO ${CONFIRMED_MMR_PEAKS_TABLE} (
      peak_height, peak_hash, event_blocks_count, from_slot, to_slot
    ) VALUES (?, ?, ?, ?, NULL)`,
    [
      advanced.newPeakHeight,
      advanced.newPeakHash,
      advanced.nextState.eventBlocksCount.toString(),
      leaf.fromSlot,
    ],
  );
};

/**
 * Replaces the state-queue projection tables directly from seeded outputs.
 * Used by test helpers that bypass `FactStore` to seed stub state-queue facts.
 */
export const replaceSeededStateQueueOutputsIn = async (
  tx: SqlTx,
  dialect: Dialect,
  config: StateQueueProjectionConfig,
  slot: number,
  outputs: readonly SeedOutput[],
): Promise<void> => {
  const address = Buffer.from(config.address, "hex");
  await tx.query(`DELETE FROM ${STATE_QUEUE_OUTPUTS_TABLE}`);
  await tx.query(`DELETE FROM ${STATE_QUEUE_HEALTH_TABLE}`);
  await tx.query(`DELETE FROM ${CONFIRMED_MMR_LEAVES_TABLE}`);
  await tx.query(`DELETE FROM ${CONFIRMED_MMR_PEAKS_TABLE}`);
  const rows: DecodedQueueRow[] = [];
  for (const { outRef, output } of outputs) {
    const decoded = decodeQueueRow(
      outRef,
      output,
      address,
      config.policyId,
      slot,
      null,
    );
    if (decoded !== null) rows.push(decoded);
  }
  if (rows.length === 0) return;
  await insertQueueRowsIn(tx, rows);
  const health = await computeHealthFromTableIn(tx);
  await writeHealthIn(tx, dialect, slot, health);
};

export const stateQueueDerivation = (
  config: StateQueueProjectionConfig,
): DerivationHook => {
  const address = Buffer.from(config.address, "hex");
  return {
    name: STATE_QUEUE_OUTPUTS_TABLE,
    writes: [
      STATE_QUEUE_OUTPUTS_TABLE,
      STATE_QUEUE_HEALTH_TABLE,
      CONFIRMED_MMR_LEAVES_TABLE,
      CONFIRMED_MMR_PEAKS_TABLE,
    ],
    apply: async (context) => {
      const slot = context.block.point.slot;
      let changed = false;
      let needsFullWalk = false;
      let health: QueueHealthState | null | undefined;

      for (const { tx, created, spent } of context.qualified) {
        const createdRows: DecodedQueueRow[] = [];
        for (const entry of created) {
          const row = decodeQueueRow(
            entry.outRef,
            entry.output,
            address,
            config.policyId,
            slot,
            tx.index,
          );
          if (row !== null) createdRows.push(row);
        }
        const spentRows = await closeSpentQueueRowsIn(
          context.tx,
          context.dialect,
          slot,
          spent,
        );
        if (spentRows.length === 0 && createdRows.length === 0) continue;

        changed = true;
        if (health === undefined) {
          health = await readCurrentHealthIn(context.tx, context.dialect);
        }
        if (!needsFullWalk) {
          const next = await tryIncrementalHealthIn(
            context.tx,
            health,
            spentRows,
            createdRows,
          );
          if (next === null) needsFullWalk = true;
          else health = next;
        }
        await insertQueueRowsIn(context.tx, createdRows);
        const spentRoot = spentRows.find((r) => r.kind === "root");
        const createdRoot = createdRows.find((r) => r.kind === "root");
        if (
          spentRoot !== undefined &&
          createdRoot !== undefined &&
          spentRoot.eventBlocksCount !== null &&
          createdRoot.eventBlocksCount !== null &&
          createdRoot.eventBlocksCount > spentRoot.eventBlocksCount
        ) {
          const removed = orderedSplice(spentRows, createdRoot);
          if (
            !removed ||
            !removed.at(-1)?.headerHash?.equals(createdRoot.headerHash!)
          )
            continue;
          const events = removed.filter(
            (node) =>
              node.withdrawalsRoot !== null &&
              node.forcedTransactionsRoot !== null &&
              SDK.headerNeedsMmrEntry(
                node.withdrawalsRoot,
                node.forcedTransactionsRoot,
              ),
          );
          if (
            createdRoot.eventBlocksCount !==
            spentRoot.eventBlocksCount + BigInt(events.length)
          )
            continue;
          let index = spentRoot.eventBlocksCount;
          for (const node of events) {
            const leaf = {
              withdrawalsRoot: node.withdrawalsRoot!,
              forcedTransactionsRoot: node.forcedTransactionsRoot!,
              fromSlot: slot,
            };
            await insertConfirmedMmrLeafIn(context.tx, {
              ...leaf,
              leafIndex: Number(index),
              headerHash: node.headerHash!,
            });
            await appendConfirmedMmrPeakIn(context.tx, {
              ...leaf,
              expectedCount: index,
            });
            index++;
          }
        }
      }

      if (!changed) return;
      const finalHealth =
        needsFullWalk || health == null
          ? await computeHealthFromTableIn(context.tx)
          : health;
      await writeHealthIn(context.tx, context.dialect, slot, finalHealth);
    },
    seed: async (context) => {
      const rows: DecodedQueueRow[] = [];
      for (const { outRef, output } of context.outputs) {
        const decoded = decodeQueueRow(
          outRef,
          output,
          address,
          config.policyId,
          context.slot,
          null,
        );
        if (decoded !== null) rows.push(decoded);
      }
      if (rows.length === 0) return;
      await insertQueueRowsIn(context.tx, rows);
      const health = await computeHealthFromTableIn(context.tx);
      await writeHealthIn(context.tx, context.dialect, context.slot, health);
    },
  };
};
