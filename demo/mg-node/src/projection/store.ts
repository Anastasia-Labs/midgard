import { DatabaseSync } from "node:sqlite";

import { buildSqliteCachePragmaSql } from "@al-ft/midgard-fault-proofs/ledger-store/sqlite";
import type {
  EagerLandedTipHandlers,
  ReplicaAppliedBlock,
  ReplicaHeadLevel,
  ReplicaHeadLevelChange,
  ReplicaRollbackEvent,
  ReplicaSnapshotBootstrapEvent,
} from "@al-ft/midgard-replica";

import {
  bulkDeleteSpentUtxos,
  bulkDeleteUtxos,
  bulkInsertTxInclusions,
  bulkUpsertUtxos,
  extractOutputAddressFast,
  prepareBlockWriteData,
  prepareBulkWriteStmts,
  PROJECTION_WAL_JOURNAL_SIZE_LIMIT_BYTES,
  type ProjectionBulkStmts,
  WAL_PASSIVE_CHECKPOINT_ROW_THRESHOLD,
  writeBlockMetadataAndEvents,
} from "./bulk-write.js";
import { MgNodeProjectionQueries } from "./queries.js";
import type { HistoricalLedgerStore } from "./reader.js";
import {
  ADDRESS_HISTORY_DDL,
  decodeOutRefList,
  decodeUndoRows,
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
  private readonly bulkStmts: ProjectionBulkStmts;
  private readonly isMemory: boolean;
  private walDirtyRows = 0;
  private nextSeq = 0;

  constructor(options: MgNodeProjectionOptions) {
    this.archive = options.archive === true;
    this.indexHistory = this.archive || options.indexHistory === true;
    this.isMemory = options.path === ":memory:";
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
      inMemory: this.isMemory,
    });
    const walPragmas = this.isMemory
      ? ""
      : `PRAGMA wal_autocheckpoint = 0; PRAGMA journal_size_limit = ${PROJECTION_WAL_JOURNAL_SIZE_LIMIT_BYTES};`;
    this.db = new DatabaseSync(options.path);
    this.db.exec(
      `PRAGMA journal_mode = WAL; PRAGMA synchronous = NORMAL; PRAGMA busy_timeout = 5000; ${walPragmas} ${cachePragmas}`,
    );
    this.db.exec(PROJECTION_CORE_DDL);
    ensureProjectionSchemaUpgrades(this.db);
    if (this.indexHistory) this.db.exec(ADDRESS_HISTORY_DDL);
    this.db.exec(RETAINED_DA_PAYLOADS_DDL);

    const flags = { indexHistory: this.indexHistory };
    this.queries = new MgNodeProjectionQueries(this.db, flags);
    this.stmts = prepareWriteStmts(this.db, flags);
    this.bulkStmts = prepareBulkWriteStmts(this.db);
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

  private maybePassiveWalCheckpoint(mutatedRows: number): void {
    if (this.isMemory) return;
    this.walDirtyRows += mutatedRows;
    if (this.walDirtyRows < WAL_PASSIVE_CHECKPOINT_ROW_THRESHOLD) return;
    this.walDirtyRows = 0;
    // PASSIVE never blocks concurrent WAL readers on the HTTP thread.
    this.db.exec("PRAGMA wal_checkpoint(PASSIVE);");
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
    const addrCache = new Map<string, string>();
    for await (const entry of event.ledger.entries()) {
      const outputCbor = toBuffer(entry.output);
      entries.push({
        outref: toBuffer(entry.outRef),
        address: extractOutputAddressFast(outputCbor, addrCache),
        outputCbor,
      });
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
      entries.sort((a, b) => Buffer.compare(a.outref, b.outref));
      bulkUpsertUtxos(this.bulkStmts, this.stmts.upsertUtxo, entries);
      this.nextSeq = 0;
      this.stmts.setMeta.run("anchor_header_hash", anchor.headerHash);
      this.stmts.setMeta.run("anchor_utxos_root", anchor.utxosRoot);
      this.stmts.setMeta.run("anchor_head_level", anchor.headLevel);
      this.setTipMeta(anchor);
    });
    this.queries.setCachedAnchor(anchor);
    this.queries.setCachedTip(anchor);
    this.queries.invalidateMergedMmrCache();
    this.maybePassiveWalCheckpoint(entries.length);
  }

  applyBlock(block: ReplicaAppliedBlock): void {
    const prepared = prepareBlockWriteData(block, this.indexHistory);
    const {
      headerHashBuf,
      producedRows,
      producedOutRefsBlob,
      spentOutRefs,
      txRows,
      sortedTxRows,
    } = prepared;

    let newAnchor: ProjectionTip | undefined;
    let newTip: ProjectionTip | undefined;
    this.inTransaction(() => {
      const seq = this.nextSeq + 1;
      const spentAddrByOutRef = this.indexHistory
        ? new Map<string, string>()
        : undefined;
      const spentRows = bulkDeleteSpentUtxos(
        this.bulkStmts,
        this.stmts.deleteUtxoReturning,
        spentOutRefs,
        spentAddrByOutRef,
      );

      bulkUpsertUtxos(this.bulkStmts, this.stmts.upsertUtxo, producedRows);

      this.stmts.insertUndo.run(
        headerHashBuf,
        seq,
        encodeUndoRows(spentRows),
        producedOutRefsBlob,
      );

      bulkInsertTxInclusions(
        this.bulkStmts,
        this.stmts.insertTx,
        sortedTxRows,
        headerHashBuf,
        seq,
      );

      writeBlockMetadataAndEvents(
        this.stmts,
        block,
        prepared,
        seq,
        spentAddrByOutRef,
        {
          archive: this.archive,
          txRetentionBlocks: this.txRetentionBlocks,
          retainedDaPayloadBlocks: this.retainedDaPayloadBlocks,
          eventRetentionMs: this.eventRetentionMs,
        },
      );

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
    this.maybePassiveWalCheckpoint(
      spentOutRefs.length + producedRows.length + txRows.length,
    );
  }

  applyRollback(event: ReplicaRollbackEvent): void {
    let newTip: ProjectionTip | undefined;
    let rolledBackRows = 0;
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
        const producedToDrop = decodeOutRefList(undoRow.produced_outrefs);
        const spentToRestore = decodeUndoRows(undoRow.spent_utxos);
        rolledBackRows += producedToDrop.length + spentToRestore.length;
        bulkDeleteUtxos(this.bulkStmts, this.stmts.deleteUtxo, producedToDrop);
        bulkUpsertUtxos(this.bulkStmts, this.stmts.upsertUtxo, spentToRestore);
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
    this.maybePassiveWalCheckpoint(rolledBackRows);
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
