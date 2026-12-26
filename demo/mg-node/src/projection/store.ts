import { DatabaseSync } from "node:sqlite";

import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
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
  deleteAddressHistory,
  insertAddressHistory,
  readTxMoves,
} from "./address-history.js";
import {
  bulkDeleteUtxos,
  bulkInsertTxs,
  bulkMarkSpent,
  bulkUpsertUtxos,
  extractOutputAddressFast,
  prepareBlockWriteData,
  prepareBulkWriteStmts,
  PROJECTION_WAL_JOURNAL_SIZE_LIMIT_BYTES,
  type ProjectionBlock,
  type ProjectionBulkStmts,
  WAL_PASSIVE_CHECKPOINT_ROW_THRESHOLD,
  writeBlockMetadataAndEvents,
} from "./bulk-write.js";
import { MgNodeProjectionQueries } from "./queries.js";
import { createTipReader } from "./reader.js";
import {
  ADDRESS_HISTORY_DDL,
  decodeOutRefList,
  encodeOutRefList,
  HEAD_LEVEL_RANK,
  isReplicaHeadLevel,
  LIVE_UTXO_COLUMNS,
  LIVE_UTXO_INDEX,
  PROJECTION_CORE_DDL,
  PROJECTION_SCHEMA_VERSION,
  RETAINED_DA_BLOBS_DDL,
} from "./schema.js";
import {
  type BlockEventEntryRow,
  type LandedBlockRow,
  type ProjectedDepositRow,
  type ProjectedTxInclusion,
  type ProjectedTxStatusRow,
  type ProjectedWithdrawalRow,
  type ProjectionTip,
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
};

export const DEFAULT_RETAINED_DA_PAYLOAD_BLOCKS = 512;
export const DEFAULT_BLOCK_MATURITY_MS = 600_000;

export type MgNodeProjectionOptions = Readonly<{
  path: string;
  archive?: boolean;
  retainedDaPayloadBlocks?: number;
  /** Block maturity duration in ms. Deposits, withdrawals and transaction inclusions are retained for `>= 2 * blockMaturityMs`; a transaction body only until its block is final. An archive keeps everything. */
  blockMaturityMs?: number;
  /** Optional SQLite page cache budget in bytes (default: 128 MiB / `MIDGARD_SQLITE_CACHE_BYTES`). */
  cacheSizeBytes?: number;
  /** Optional SQLite mmap budget in bytes (default: 256 MiB / `MIDGARD_SQLITE_MMAP_BYTES`). */
  mmapSizeBytes?: number;
}>;

const assertProjectionSchemaVersion = (
  db: DatabaseSync,
  path: string,
): void => {
  const hasMeta = db
    .prepare("SELECT 1 FROM sqlite_schema WHERE name = 'projection_meta'")
    .get();
  if (hasMeta === undefined) return;
  const stored = db
    .prepare("SELECT value FROM projection_meta WHERE key = 'schema_version'")
    .get()?.value;
  if (stored !== PROJECTION_SCHEMA_VERSION) {
    throw new Error(
      `${path} has projection schema ${String(stored)}; this build needs ${PROJECTION_SCHEMA_VERSION}. Delete the whole mg-node data directory and start again: the node rebuilds it from L1 and its peers.`,
    );
  }
};

export class MgNodeProjectionStore {
  readonly db: DatabaseSync;
  readonly archive: boolean;
  private readonly retainedDaPayloadBlocks: number;
  private readonly eventRetentionMs: number;
  private readonly queries: MgNodeProjectionQueries;
  readonly readAtTip: ReturnType<typeof createTipReader>;
  private readonly stmts: ProjectionWriteStmts;
  private readonly bulkStmts: ProjectionBulkStmts;
  private readonly isMemory: boolean;
  private walDirtyRows = 0;

  constructor(options: MgNodeProjectionOptions) {
    this.archive = options.archive === true;
    this.isMemory = options.path === ":memory:";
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
    // Building a snapshot's address index may sort millions of outrefs.
    const tempStore = this.isMemory ? "MEMORY" : "FILE";
    const walPragmas = this.isMemory
      ? ""
      : `PRAGMA wal_autocheckpoint = 0; PRAGMA journal_size_limit = ${PROJECTION_WAL_JOURNAL_SIZE_LIMIT_BYTES};`;
    this.db = new DatabaseSync(options.path);
    this.db.exec(
      `PRAGMA journal_mode = WAL; PRAGMA synchronous = NORMAL; PRAGMA busy_timeout = 5000; PRAGMA temp_store = ${tempStore}; ${walPragmas} ${cachePragmas}`,
    );
    assertProjectionSchemaVersion(this.db, options.path);
    this.db.exec(PROJECTION_CORE_DDL);
    if (this.archive) this.db.exec(ADDRESS_HISTORY_DDL);
    this.db.exec(RETAINED_DA_BLOBS_DDL);

    const flags = { archive: this.archive };
    this.queries = new MgNodeProjectionQueries(this.db, flags);
    this.readAtTip = createTipReader(this.db, this.queries);
    this.stmts = prepareWriteStmts(this.db, flags);
    this.bulkStmts = prepareBulkWriteStmts(this.db, flags);
    this.stmts.setMeta.run("schema_version", PROJECTION_SCHEMA_VERSION);
  }

  close(): void {
    this.db.close();
  }

  private beginWrite(): void {
    // Checkpoint before the next write. A maintenance failure after COMMIT
    // would cause the replay driver to retry an already durable delta.
    if (
      !this.isMemory &&
      this.walDirtyRows >= WAL_PASSIVE_CHECKPOINT_ROW_THRESHOLD
    ) {
      this.db.exec("PRAGMA wal_checkpoint(PASSIVE);");
      this.walDirtyRows = 0;
    }
    this.db.exec("BEGIN IMMEDIATE");
  }

  private inTransaction<T>(fn: () => T): T {
    this.beginWrite();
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
      onBlockApplied: async (block: ReplicaAppliedBlock) => {
        if (block.view.withdrawals.length > 0)
          await ledgerEd25519SignatureReady();
        this.applyBlock(block);
      },
      onRollback: (event: ReplicaRollbackEvent) => this.applyRollback(event),
      onHeadLevelsChanged: (changes: readonly ReplicaHeadLevelChange[]) =>
        this.applyHeadLevelChanges(changes),
    });
  }

  async applySnapshotBootstrap(
    event: ReplicaSnapshotBootstrapEvent,
  ): Promise<void> {
    const anchor: ProjectionTip = {
      headerHash: event.headerHash,
      utxosRoot: event.utxosRoot,
      headLevel: event.headLevel,
      seq: 0,
    };
    // Keep the live projection readable until the entire stream succeeds.
    // Stage on disk with the writer so a snapshot cannot exhaust the JS heap.
    let rows = 0;
    this.beginWrite();
    try {
      this.db.exec(`CREATE TABLE snapshot_utxos ${LIVE_UTXO_COLUMNS}`);
      const insert = this.db.prepare(
        "INSERT INTO snapshot_utxos (outref, address, output_cbor) VALUES (?, ?, ?)",
      );
      const addrCache = new Map<string, string>();
      for await (const { outRef, output } of event.ledger.entries()) {
        insert.run(outRef, extractOutputAddressFast(output, addrCache), output);
        rows += 1;
      }
      this.db.exec(
        "DROP TABLE live_utxos; DELETE FROM block_undo; DELETE FROM landed_blocks; DELETE FROM tx_inclusions; DELETE FROM tx_bodies; DELETE FROM projection_meta WHERE key = 'tx_pruned_seq'; DELETE FROM block_deposits; DELETE FROM block_withdrawals; DELETE FROM block_forced_transactions; DELETE FROM retained_da_blobs;",
      );
      if (this.archive) this.db.exec("DELETE FROM address_history;");
      this.db.exec(`ALTER TABLE snapshot_utxos RENAME TO live_utxos;
        ${LIVE_UTXO_INDEX}`);
      this.stmts.setMeta.run("anchor_header_hash", anchor.headerHash);
      this.stmts.setMeta.run("anchor_utxos_root", anchor.utxosRoot);
      this.stmts.setMeta.run("anchor_head_level", anchor.headLevel);
      this.setTipMeta(anchor);
      this.db.exec("COMMIT");
    } catch (error) {
      this.db.exec("ROLLBACK");
      throw error;
    }
    this.queries.setCachedAnchor(anchor);
    this.queries.setCachedTip(anchor);
    this.queries.invalidateMergedMmrCache();
    this.walDirtyRows += rows;
  }

  applyBlock(block: ProjectionBlock): void {
    const prepared = prepareBlockWriteData(block);
    const moves = this.archive ? readTxMoves(prepared.txRows) : undefined;
    const {
      headerHashBuf,
      producedRows,
      producedOutRefsBlob,
      spentOutRefs,
      txRows,
    } = prepared;

    let newAnchor: ProjectionTip | undefined;
    const seq = (this.tip()?.seq ?? 0) + 1;
    const newTip: ProjectionTip = {
      headerHash: block.headerHash,
      utxosRoot: block.header.utxosRoot,
      headLevel: block.headLevel,
      seq,
    };
    this.inTransaction(() => {
      // A withdrawal takes from the parent's ledger, before this block spends.
      const withdrawnAddresses = prepared.withdrawals.map(({ outRef }) =>
        outRef === null
          ? null
          : ((this.stmts.selectLiveAddress.get(outRef)?.address as
              | string
              | undefined) ?? null),
      );
      const spentAddresses =
        moves === undefined ? undefined : new Map<string, string>();
      bulkMarkSpent(this.bulkStmts, spentOutRefs, seq, spentAddresses);

      bulkUpsertUtxos(this.bulkStmts, this.stmts.upsertUtxo, producedRows, seq);

      this.stmts.insertUndo.run(
        headerHashBuf,
        seq,
        encodeOutRefList(spentOutRefs),
        producedOutRefsBlob,
      );

      bulkInsertTxs(this.bulkStmts, this.stmts, txRows, seq);
      if (moves !== undefined && spentAddresses !== undefined)
        insertAddressHistory(
          this.bulkStmts,
          this.stmts,
          moves,
          spentAddresses,
          seq,
        );

      writeBlockMetadataAndEvents(
        this.stmts,
        block,
        prepared,
        seq,
        withdrawnAddresses,
        {
          archive: this.archive,
          retainedDaPayloadBlocks: this.retainedDaPayloadBlocks,
          eventRetentionMs: this.eventRetentionMs,
        },
      );

      if (seq === 1 && this.queries.anchor() === undefined) {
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

      this.setTipMeta(newTip);
    });
    if (newAnchor !== undefined) this.queries.setCachedAnchor(newAnchor);
    this.queries.setCachedTip(newTip);
    if (HEAD_LEVEL_RANK[block.headLevel] >= 2) {
      this.queries.invalidateMergedMmrCache();
    }
    this.walDirtyRows +=
      spentOutRefs.length +
      producedRows.length +
      txRows.length +
      prepared.blobs.length;
  }

  applyRollback(event: ReplicaRollbackEvent): void {
    let rolledBackRows = 0;
    const newTip = this.inTransaction(() => {
      for (const headerHashHex of event.rolledBackHeaders) {
        const headerHashBuf = Buffer.from(headerHashHex, "hex");
        const undoRow = this.stmts.selectUndo.get(headerHashBuf) as
          | {
              seq: number;
              spent_outrefs: Uint8Array;
              produced_outrefs: Uint8Array;
            }
          | undefined;
        if (undoRow === undefined) {
          throw new Error(
            `Cannot rollback projection across ${headerHashHex}: missing block_undo row`,
          );
        }
        const seq = Number(undoRow.seq);
        const producedToDrop = decodeOutRefList(undoRow.produced_outrefs);
        const spentToRestore = decodeOutRefList(undoRow.spent_outrefs);
        rolledBackRows += producedToDrop.length + spentToRestore.length;
        bulkDeleteUtxos(this.bulkStmts, producedToDrop);
        const spentAddresses = this.archive
          ? new Map<string, string>()
          : undefined;
        bulkMarkSpent(this.bulkStmts, spentToRestore, null, spentAddresses);
        if (spentAddresses !== undefined)
          deleteAddressHistory(
            this.stmts,
            this.stmts.selectTxBodiesBySeq.all(seq).map((row) => ({
              txIdBuf: toBuffer(row.tx_id),
              txCborBuf: toBuffer(row.tx_cbor),
            })),
            spentAddresses,
            seq,
          );
        this.stmts.deleteUndo.run(headerHashBuf);
        this.stmts.deleteTxBodiesBySeq.run(seq);
        this.stmts.deleteTxsBySeq.run(seq);
        this.stmts.deleteBlock.run(headerHashBuf);
        this.stmts.deleteDepositsByHeader.run(headerHashBuf);
        this.stmts.deleteWithdrawalsByHeader.run(headerHashBuf);
        this.stmts.deleteForcedTxsByHeader.run(headerHashBuf);
        this.stmts.deleteRetainedBlobsByHeader.run(headerHashBuf);
      }
      const targetRow = this.stmts.selectBlockSeq.get(
        Buffer.from(event.toHeaderHash, "hex"),
      ) as { seq: number; head_level: string } | undefined;
      const targetSeq = targetRow === undefined ? 0 : Number(targetRow.seq);
      const targetHead: ReplicaHeadLevel =
        targetRow !== undefined && isReplicaHeadLevel(targetRow.head_level)
          ? targetRow.head_level
          : (this.queries.anchor()?.headLevel ?? "merged");
      const tip = {
        headerHash: event.toHeaderHash,
        utxosRoot: event.toUtxosRoot,
        headLevel: targetHead,
        seq: targetSeq,
      };
      this.setTipMeta(tip);
      return tip;
    });
    this.queries.setCachedTip(newTip);
    this.queries.invalidateMergedMmrCache();
    this.walDirtyRows += rolledBackRows;
  }

  applyHeadLevelChanges(changes: readonly ReplicaHeadLevelChange[]): void {
    if (changes.length === 0) return;
    let updatedTip: ProjectionTip | undefined;
    let updatedAnchor: ProjectionTip | undefined;
    let prunedRows = 0;
    this.inTransaction(() => {
      let maxFinalSeq = 0;
      const currentTip = this.tip();
      const anchor = this.queries.anchor();
      for (const change of changes) {
        const hashBuf = Buffer.from(change.headerHash, "hex");
        const rank = HEAD_LEVEL_RANK[change.headLevel];
        // A snapshot anchor has no landed_blocks row. Its level lives in
        // metadata even after a new block replaces it as the tip.
        if (anchor?.headerHash === change.headerHash) {
          this.stmts.setMeta.run("anchor_head_level", change.headLevel);
          updatedAnchor = { ...anchor, headLevel: change.headLevel };
        } else {
          this.stmts.updateBlockHead.run(change.headLevel, rank, hashBuf);
        }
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
      if (maxFinalSeq > 0) {
        for (const row of this.stmts.selectSpentBelowSeq.all(maxFinalSeq)) {
          const spent = decodeOutRefList(row.spent_outrefs as Uint8Array);
          bulkDeleteUtxos(this.bulkStmts, spent);
          prunedRows += spent.length;
        }
        this.stmts.pruneUndoBelowSeq.run(maxFinalSeq);
        if (!this.archive) this.stmts.pruneTxBodiesBelowSeq.run(maxFinalSeq);
      }
    });
    this.walDirtyRows += prunedRows;
    if (updatedAnchor !== undefined)
      this.queries.setCachedAnchor(updatedAnchor);
    if (updatedTip !== undefined) this.queries.setCachedTip(updatedTip);
    this.queries.invalidateMergedMmrCache();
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
  queryBlock = (headerHash: Buffer) => this.queries.queryBlock(headerHash);
  queryBlockTxHashes = (
    input: Parameters<MgNodeProjectionQueries["queryBlockTxHashes"]>[0],
  ) => this.queries.queryBlockTxHashes(input);
  queryTxByHash = (txId: Buffer) => this.queries.queryTxByHash(txId);
  queryDepositProjection = (eventId: Buffer) =>
    this.queries.queryDepositProjection(eventId);
  queryWithdrawalProjection = (eventId: Buffer) =>
    this.queries.queryWithdrawalProjection(eventId);
  queryBlockWithdrawalEntries = (headerHash: Buffer) =>
    this.queries.queryBlockWithdrawalEntries(headerHash);
  queryMergedEventBlockProof = (headerHashHex: string) =>
    this.queries.queryMergedEventBlockProof(headerHashHex);
  queryTxs = (input: Parameters<MgNodeProjectionQueries["queryTxs"]>[0]) =>
    this.queries.queryTxs(input);
  queryEvents = (...page: Parameters<MgNodeProjectionQueries["queryEvents"]>) =>
    this.queries.queryEvents(...page);
  queryRetainedManifest = (headerHash: Buffer) =>
    this.queries.queryRetainedManifest(headerHash);
  queryRetainedBlob = (blobId: Buffer) =>
    this.queries.queryRetainedBlob(blobId);
}
