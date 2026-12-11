import { DatabaseSync } from "node:sqlite";

import { computeDaSha256Hash } from "@al-ft/midgard-core/da-transport";
import { buildSqliteCachePragmaSql } from "@al-ft/midgard-fault-proofs/ledger-store/sqlite";
import type {
  EagerLandedTipHandlers,
  ReplicaAppliedBlock,
  ReplicaHeadLevel,
  ReplicaHeadLevelChange,
  ReplicaRollbackEvent,
  ReplicaSnapshotBootstrapEvent,
} from "@al-ft/midgard-replica";
import * as SDKDa from "@al-ft/midgard-sdk/da";

import { MgNodeProjectionQueries } from "./queries.js";
import type { HistoricalLedgerStore } from "./reader.js";
import {
  ADDRESS_HISTORY_DDL,
  decodeOutRefList,
  decodeUndoRows,
  encodeOutRefList,
  encodeUndoRows,
  ensureProjectionSchemaUpgrades,
  HEAD_LEVEL_RANK,
  isReplicaHeadLevel,
  type LiveUtxoRow,
  PROJECTION_CORE_DDL,
  PROJECTION_SCHEMA_VERSION,
  RETAINED_DA_PAYLOADS_DDL,
} from "./schema.js";
import {
  type BlockEventEntryRow,
  type LandedBlockRow,
  type ProjectedDepositRow,
  type ProjectedTxInclusion,
  type ProjectedTxStatusRow,
  type ProjectedWithdrawalRow,
  type ProjectionTip,
  type RetainedDaPayloadMeta,
  type RetainedDaPayloadRow,
  toBuffer,
} from "./types.js";
import {
  collectTxAddresses,
  decodeLiveRow,
  insertBlockEvents,
  prepareWriteStmts,
  type ProjectionWriteStmts,
} from "./write-helpers.js";

export type {
  BlockEventEntryRow,
  LandedBlockRow,
  ProjectedDepositRow,
  ProjectedTxInclusion,
  ProjectedTxStatusRow,
  ProjectedWithdrawalRow,
  ProjectionTip,
  RetainedDaPayloadMeta,
  RetainedDaPayloadRow,
};

export const DEFAULT_TX_RETENTION_BLOCKS = 4_096;
export const DEFAULT_RETAINED_DA_PAYLOAD_BLOCKS = 512;
export const DEFAULT_BLOCK_MATURITY_MS = 600_000;

export type MgNodeProjectionOptions = Readonly<{
  path: string;
  indexHistory?: boolean;
  archive?: boolean;
  txRetentionBlocks?: number;
  retainedDaPayloadBlocks?: number;
  /** Block maturity duration in ms; `block_deposits` and `block_withdrawals` are retained for `>= 2 * blockMaturityMs`. */
  blockMaturityMs?: number;
  /** Optional SQLite page cache budget in bytes (default: 128 MiB / `MIDGARD_SQLITE_CACHE_BYTES`). */
  cacheSizeBytes?: number;
  /** Optional SQLite mmap budget in bytes (default: 256 MiB / `MIDGARD_SQLITE_MMAP_BYTES`). */
  mmapSizeBytes?: number;
}>;

export class MgNodeProjectionStore {
  readonly db: DatabaseSync;
  readonly archive: boolean;
  readonly indexHistory: boolean;
  private readonly txRetentionBlocks: number;
  private readonly retainedDaPayloadBlocks: number;
  private readonly eventRetentionMs: number;
  private readonly queries: MgNodeProjectionQueries;
  private readonly stmts: ProjectionWriteStmts;
  private nextSeq = 0;

  constructor(options: MgNodeProjectionOptions) {
    this.archive = options.archive === true;
    this.indexHistory = this.archive || options.indexHistory === true;
    this.txRetentionBlocks =
      options.txRetentionBlocks ?? DEFAULT_TX_RETENTION_BLOCKS;
    this.retainedDaPayloadBlocks =
      options.retainedDaPayloadBlocks ?? DEFAULT_RETAINED_DA_PAYLOAD_BLOCKS;
    const blockMaturityMs =
      options.blockMaturityMs ?? DEFAULT_BLOCK_MATURITY_MS;
    this.eventRetentionMs = Math.max(0, blockMaturityMs * 2);

    const cachePragmas = buildSqliteCachePragmaSql({
      cacheSizeBytes: options.cacheSizeBytes,
      mmapSizeBytes: options.mmapSizeBytes,
      inMemory: options.path === ":memory:",
    });
    this.db = new DatabaseSync(options.path);
    this.db.exec(
      `PRAGMA journal_mode = WAL; PRAGMA synchronous = NORMAL; PRAGMA busy_timeout = 5000; ${cachePragmas}`,
    );
    this.db.exec(PROJECTION_CORE_DDL);
    ensureProjectionSchemaUpgrades(this.db);
    if (this.indexHistory) this.db.exec(ADDRESS_HISTORY_DDL);
    this.db.exec(RETAINED_DA_PAYLOADS_DDL);

    const flags = { indexHistory: this.indexHistory };
    this.queries = new MgNodeProjectionQueries(this.db, flags);
    this.stmts = prepareWriteStmts(this.db, flags);
    this.stmts.setMeta.run("schema_version", PROJECTION_SCHEMA_VERSION);
    const maxRow = this.db
      .prepare("SELECT COALESCE(MAX(seq), 0) AS max_seq FROM landed_blocks")
      .get() as { max_seq: number } | undefined;
    this.nextSeq = Number(maxRow?.max_seq ?? 0);
  }

  close(): void {
    this.db.close();
  }

  private inTransaction<T>(fn: () => T): T {
    this.db.exec("BEGIN IMMEDIATE");
    try {
      const result = fn();
      this.db.exec("COMMIT");
      return result;
    } catch (error) {
      this.db.exec("ROLLBACK");
      throw error;
    }
  }

  private setTipMeta(tip: ProjectionTip): void {
    this.stmts.setMeta.run("tip_header_hash", tip.headerHash);
    this.stmts.setMeta.run("tip_utxos_root", tip.utxosRoot);
    this.stmts.setMeta.run("tip_head_level", tip.headLevel);
    this.stmts.setMeta.run("tip_seq", tip.seq.toString());
  }

  handlers(): EagerLandedTipHandlers {
    return Object.freeze({
      onSnapshotBootstrapped: (event: ReplicaSnapshotBootstrapEvent) =>
        this.applySnapshotBootstrap(event),
      onBlockApplied: (block: ReplicaAppliedBlock) => this.applyBlock(block),
      onRollback: (event: ReplicaRollbackEvent) => this.applyRollback(event),
      onHeadLevelsChanged: (changes: readonly ReplicaHeadLevelChange[]) =>
        this.applyHeadLevelChanges(changes),
    });
  }

  async applySnapshotBootstrap(
    event: ReplicaSnapshotBootstrapEvent,
  ): Promise<void> {
    const entries: LiveUtxoRow[] = [];
    for await (const entry of event.ledger.entries()) {
      entries.push(
        decodeLiveRow(toBuffer(entry.outRef), toBuffer(entry.output)),
      );
    }
    const anchor: ProjectionTip = {
      headerHash: event.headerHash,
      utxosRoot: event.utxosRoot,
      headLevel: event.headLevel,
      seq: 0,
    };
    this.inTransaction(() => {
      this.db.exec(
        "DELETE FROM live_utxos; DELETE FROM block_undo; DELETE FROM landed_blocks; DELETE FROM tx_inclusions; DELETE FROM block_deposits; DELETE FROM block_withdrawals; DELETE FROM retained_da_payloads;",
      );
      if (this.indexHistory) this.db.exec("DELETE FROM address_history;");
      for (const row of entries) {
        this.stmts.upsertUtxo.run(row.outref, row.address, row.outputCbor);
      }
      this.nextSeq = 0;
      this.stmts.setMeta.run("anchor_header_hash", anchor.headerHash);
      this.stmts.setMeta.run("anchor_utxos_root", anchor.utxosRoot);
      this.stmts.setMeta.run("anchor_head_level", anchor.headLevel);
      this.setTipMeta(anchor);
    });
    this.queries.setCachedAnchor(anchor);
    this.queries.setCachedTip(anchor);
    this.queries.invalidateMergedMmrCache();
  }

  applyBlock(block: ReplicaAppliedBlock): void {
    const headerHashBuf = Buffer.from(block.headerHash, "hex");
    const parentHashBuf = Buffer.from(block.prevHeaderHash, "hex");
    const utxosRootBuf = Buffer.from(block.header.utxosRoot, "hex");
    const depositsRootBuf = Buffer.from(block.header.depositsRoot, "hex");
    const withdrawalsRootBuf = Buffer.from(block.header.withdrawalsRoot, "hex");
    const forcedTransactionsRootBuf = Buffer.from(
      block.header.forcedTransactionsRoot,
      "hex",
    );
    const endTimeMs = Number(block.header.endTime);
    const producedRows: LiveUtxoRow[] = [];
    const producedOutRefs: Buffer[] = [];
    for (const [outRefHex, outputBuf] of block.produced) {
      const outRefBuf = Buffer.from(outRefHex, "hex");
      producedOutRefs.push(outRefBuf);
      producedRows.push(decodeLiveRow(outRefBuf, outputBuf));
    }
    const payloadCbor =
      block.payloadEnvelopeCbor ?? SDKDa.encodeDaPayload(block.payload);
    const payloadSha256 = computeDaSha256Hash(payloadCbor);

    let newAnchor: ProjectionTip | undefined;
    let newTip: ProjectionTip | undefined;
    this.inTransaction(() => {
      const seq = this.nextSeq + 1;
      const spentRows: LiveUtxoRow[] = [];
      const spentAddrByOutRef = new Map<string, string>();
      for (const outRefHex of block.spent) {
        const outRefBuf = Buffer.from(outRefHex, "hex");
        const existing = this.stmts.deleteUtxoReturning.get(outRefBuf) as
          | { outref: Uint8Array; address: string; output_cbor: Uint8Array }
          | undefined;
        if (existing !== undefined) {
          const row: LiveUtxoRow = {
            outref: toBuffer(existing.outref),
            address: String(existing.address),
            outputCbor: toBuffer(existing.output_cbor),
          };
          spentRows.push(row);
          if (this.indexHistory) spentAddrByOutRef.set(outRefHex, row.address);
        }
      }

      for (const row of producedRows) {
        this.stmts.upsertUtxo.run(row.outref, row.address, row.outputCbor);
      }

      this.stmts.insertUndo.run(
        headerHashBuf,
        seq,
        encodeUndoRows(spentRows),
        encodeOutRefList(producedOutRefs),
      );

      const l2Count = block.txIds.length;
      const depCount = block.depositIds.length;
      const wdCount = block.withdrawalIds.length;
      const forcedCount = block.forcedTxIds.length;
      this.stmts.insertBlock.run(
        headerHashBuf,
        parentHashBuf,
        utxosRootBuf,
        depositsRootBuf,
        withdrawalsRootBuf,
        forcedTransactionsRootBuf,
        Number(block.header.startTime),
        endTimeMs,
        block.blockTimeMs,
        l2Count,
        depCount,
        wdCount,
        forcedCount,
        l2Count + depCount + wdCount + forcedCount,
        block.headLevel,
        HEAD_LEVEL_RANK[block.headLevel],
        seq,
      );

      const intraOutAddr = new Map<string, string>();
      for (const [txIdHex, txCborHex] of block.transactions) {
        const txIdBuf = Buffer.from(txIdHex, "hex");
        const txCborBuf = Buffer.from(txCborHex, "hex");
        this.stmts.insertTx.run(txIdBuf, headerHashBuf, txCborBuf, seq);
        if (this.stmts.insertAddressHistory !== undefined) {
          const addresses = collectTxAddresses(
            txIdBuf,
            txCborBuf,
            spentAddrByOutRef,
            intraOutAddr,
          );
          for (const address of addresses) {
            this.stmts.insertAddressHistory.run(
              address,
              txIdBuf,
              headerHashBuf,
            );
          }
        }
      }

      insertBlockEvents(
        this.stmts.insertDeposit,
        block.payload.block_body.deposits,
        headerHashBuf,
        endTimeMs,
        seq,
      );
      insertBlockEvents(
        this.stmts.insertWithdrawal,
        block.payload.block_body.withdrawals,
        headerHashBuf,
        endTimeMs,
        seq,
      );

      this.stmts.upsertRetainedPayload.run(
        headerHashBuf,
        payloadSha256,
        payloadCbor,
        seq,
      );
      if (!this.archive) {
        const txFloor = seq - this.txRetentionBlocks;
        if (txFloor > 0) {
          this.stmts.pruneTxsBelowSeq.run(txFloor);
        }
        const daFloor = seq - this.retainedDaPayloadBlocks;
        if (daFloor > 0) this.stmts.pruneRetainedPayloadsBelowSeq.run(daFloor);
        const eventCutoffMs = endTimeMs - this.eventRetentionMs;
        if (eventCutoffMs > 0) {
          this.stmts.pruneDepositsBeforeEndTime.run(eventCutoffMs);
          this.stmts.pruneWithdrawalsBeforeEndTime.run(eventCutoffMs);
        }
      }

      if (seq === 1 && this.queries.anchorHeadLevel() === undefined) {
        newAnchor = {
          headerHash: block.prevHeaderHash,
          utxosRoot: block.header.prevUtxosRoot,
          headLevel: "final",
          seq: 0,
        };
        this.stmts.setMeta.run("anchor_header_hash", newAnchor.headerHash);
        this.stmts.setMeta.run("anchor_utxos_root", newAnchor.utxosRoot);
        this.stmts.setMeta.run("anchor_head_level", newAnchor.headLevel);
      }

      this.nextSeq = seq;
      newTip = {
        headerHash: block.headerHash,
        utxosRoot: block.header.utxosRoot,
        headLevel: block.headLevel,
        seq,
      };
      this.setTipMeta(newTip);
    });
    if (newAnchor !== undefined) this.queries.setCachedAnchor(newAnchor);
    if (newTip !== undefined) this.queries.setCachedTip(newTip);
    if (HEAD_LEVEL_RANK[block.headLevel] >= 2) {
      this.queries.invalidateMergedMmrCache();
    }
  }

  applyRollback(event: ReplicaRollbackEvent): void {
    let newTip: ProjectionTip | undefined;
    this.inTransaction(() => {
      for (const headerHashHex of event.rolledBackHeaders) {
        const headerHashBuf = Buffer.from(headerHashHex, "hex");
        const undoRow = this.stmts.selectUndo.get(headerHashBuf) as
          | { spent_utxos: Uint8Array; produced_outrefs: Uint8Array }
          | undefined;
        if (undoRow === undefined) {
          throw new Error(
            `Cannot rollback projection across ${headerHashHex}: missing block_undo row`,
          );
        }
        for (const outRef of decodeOutRefList(undoRow.produced_outrefs)) {
          this.stmts.deleteUtxo.run(outRef);
        }
        for (const row of decodeUndoRows(undoRow.spent_utxos)) {
          this.stmts.upsertUtxo.run(row.outref, row.address, row.outputCbor);
        }
        this.stmts.deleteUndo.run(headerHashBuf);
        this.stmts.deleteBlock.run(headerHashBuf);
        this.stmts.deleteTxsByHeader.run(headerHashBuf);
        this.stmts.deleteDepositsByHeader.run(headerHashBuf);
        this.stmts.deleteWithdrawalsByHeader.run(headerHashBuf);
        this.stmts.deleteAddressHistoryByHeader?.run(headerHashBuf);
        this.stmts.deleteRetainedPayloadByHeader.run(headerHashBuf);
      }
      const targetRow = this.stmts.selectBlockSeq.get(
        Buffer.from(event.toHeaderHash, "hex"),
      ) as { seq: number; head_level: string } | undefined;
      const targetSeq = targetRow === undefined ? 0 : Number(targetRow.seq);
      const targetHead: ReplicaHeadLevel =
        targetRow !== undefined && isReplicaHeadLevel(targetRow.head_level)
          ? targetRow.head_level
          : (this.queries.anchorHeadLevel() ?? "merged");
      this.nextSeq = targetSeq;
      newTip = {
        headerHash: event.toHeaderHash,
        utxosRoot: event.toUtxosRoot,
        headLevel: targetHead,
        seq: targetSeq,
      };
      this.setTipMeta(newTip);
    });
    if (newTip !== undefined) this.queries.setCachedTip(newTip);
    this.queries.invalidateMergedMmrCache();
  }

  applyHeadLevelChanges(changes: readonly ReplicaHeadLevelChange[]): void {
    if (changes.length === 0) return;
    let updatedTip: ProjectionTip | undefined;
    let mergedChanged = false;
    this.inTransaction(() => {
      let maxFinalSeq = 0;
      const currentTip = this.tip();
      for (const change of changes) {
        const hashBuf = Buffer.from(change.headerHash, "hex");
        const rank = HEAD_LEVEL_RANK[change.headLevel];
        if (rank >= 2) mergedChanged = true;
        this.stmts.updateBlockHead.run(change.headLevel, rank, hashBuf);
        if (change.headLevel === "final") {
          const row = this.stmts.selectBlockSeq.get(hashBuf) as
            | { seq: number }
            | undefined;
          if (row !== undefined && Number(row.seq) > maxFinalSeq) {
            maxFinalSeq = Number(row.seq);
          }
        }
        if (
          currentTip !== undefined &&
          currentTip.headerHash === change.headerHash
        ) {
          this.stmts.setMeta.run("tip_head_level", change.headLevel);
          updatedTip = { ...currentTip, headLevel: change.headLevel };
        }
      }
      if (maxFinalSeq > 0) this.stmts.pruneUndoBelowSeq.run(maxFinalSeq);
    });
    if (updatedTip !== undefined) this.queries.setCachedTip(updatedTip);
    if (mergedChanged) this.queries.invalidateMergedMmrCache();
  }

  tip = () => this.queries.tip();
  persistedChain = () => this.queries.persistedChain();
  headAt = (minHeadLevel: ReplicaHeadLevel) =>
    this.queries.headAt(minHeadLevel);
  querySpendableUtxosByAddress = (
    input: Parameters<
      MgNodeProjectionQueries["querySpendableUtxosByAddress"]
    >[0],
  ) => this.queries.querySpendableUtxosByAddress(input);
  querySpendableUtxosByOutRefs = (
    input: Parameters<
      MgNodeProjectionQueries["querySpendableUtxosByOutRefs"]
    >[0],
  ) => this.queries.querySpendableUtxosByOutRefs(input);
  queryRecentBlocks = (
    input: Parameters<MgNodeProjectionQueries["queryRecentBlocks"]>[0],
  ) => this.queries.queryRecentBlocks(input);
  queryBlockTxHashes = (
    input: Parameters<MgNodeProjectionQueries["queryBlockTxHashes"]>[0],
  ) => this.queries.queryBlockTxHashes(input);
  queryTxByHash = (txId: Buffer) => this.queries.queryTxByHash(txId);
  queryTxStatuses = (
    txIds: readonly Buffer[],
    minHeadLevel?: ReplicaHeadLevel,
  ) => this.queries.queryTxStatuses(txIds, minHeadLevel);
  queryDepositProjection = (eventId: Buffer) =>
    this.queries.queryDepositProjection(eventId);
  queryWithdrawalProjection = (eventId: Buffer) =>
    this.queries.queryWithdrawalProjection(eventId);
  queryBlockWithdrawalEntries = (headerHash: Buffer) =>
    this.queries.queryBlockWithdrawalEntries(headerHash);
  queryMergedEventBlockProof = (headerHashHex: string) =>
    this.queries.queryMergedEventBlockProof(headerHashHex);
  queryAddressHistory = (
    input: Parameters<MgNodeProjectionQueries["queryAddressHistory"]>[0],
  ) => this.queries.queryAddressHistory(input);
  queryRetainedDaPayload = (headerHash: Buffer) =>
    this.queries.queryRetainedDaPayload(headerHash);
  queryRetainedDaPayloadMeta = (headerHash: Buffer) =>
    this.queries.queryRetainedDaPayloadMeta(headerHash);
  queryRetainedDaPayloadSha256 = (headerHash: Buffer) =>
    this.queries.queryRetainedDaPayloadSha256(headerHash);

  async readOutputsMap(
    outRefHexes: readonly string[],
    head?: ReplicaHeadLevel,
    ledgerStore?: HistoricalLedgerStore,
  ): Promise<ReadonlyMap<string, Buffer>> {
    const { rows } = await this.queries.querySpendableUtxosByOutRefs({
      outRefs: outRefHexes.map((hex) => Buffer.from(hex, "hex")),
      head,
      ledgerStore,
    });
    const map = new Map<string, Buffer>();
    for (const row of rows) map.set(row.outref.toString("hex"), row.output);
    return map;
  }
}
