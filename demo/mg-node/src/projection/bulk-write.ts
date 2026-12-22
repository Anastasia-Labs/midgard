import type { DatabaseSync, SQLInputValue, StatementSync } from "node:sqlite";

import {
  decodeMidgardTxOutput,
  encodeMidgardAddressText,
} from "@al-ft/midgard-core/codec";
import {
  readCborBytes,
  readCborMapHeader,
  readCborUnsigned,
} from "@al-ft/midgard-core/codec/cbor";
import { daBlobId, splitDaBlockBytes } from "@al-ft/midgard-core/da-blob";
import type { ReplicaAppliedBlock } from "@al-ft/midgard-replica";
import { encodeHeaderCbor } from "@al-ft/midgard-sdk/core";

import {
  encodeOutRefList,
  HEAD_LEVEL_RANK,
  type LiveUtxoRow,
} from "./schema.js";
import { toBuffer } from "./types.js";
import {
  collectTxAddresses,
  insertBlockEvents,
  type ProjectionWriteStmts,
} from "./write-helpers.js";

/** Rows per multi-row prepared SQLite statement (at most 64 * 4 = 256 bind params). */
export const PROJECTION_BULK_CHUNK_ROWS = 64;

/** Threshold of mutated rows after which a non-blocking PASSIVE WAL checkpoint runs. */
export const WAL_PASSIVE_CHECKPOINT_ROW_THRESHOLD = 4_000;

/** WAL file size cap (64 MiB) applied after passive checkpoints. */
export const PROJECTION_WAL_JOURNAL_SIZE_LIMIT_BYTES = 64 * 1024 * 1024;

const MAX_ADDRESS_CACHE_ENTRIES = 65_536;

export type ProjectionBulkStmts = Readonly<{
  upsertUtxoBatch: StatementSync;
  deleteUtxoBatch: StatementSync;
  spendUtxoBatch: StatementSync;
  unspendUtxoBatch: StatementSync;
  insertTxBatch: StatementSync;
  insertTxBodyBatch: StatementSync;
}>;

const repeatedTuple = (tuple: string, count: number): string =>
  Array.from({ length: count }, () => tuple).join(", ");

const repeatedPlaceholders = (count: number): string =>
  Array.from({ length: count }, () => "?").join(", ");

export const prepareBulkWriteStmts = (
  db: DatabaseSync,
): ProjectionBulkStmts => {
  const outRefs = repeatedPlaceholders(PROJECTION_BULK_CHUNK_ROWS);
  return {
    upsertUtxoBatch: db.prepare(
      `INSERT OR REPLACE INTO live_utxos (outref, address, output_cbor, produced_seq) VALUES ${repeatedTuple("(?, ?, ?, ?)", PROJECTION_BULK_CHUNK_ROWS)}`,
    ),
    deleteUtxoBatch: db.prepare(
      `DELETE FROM live_utxos WHERE outref IN (${outRefs})`,
    ),
    spendUtxoBatch: db.prepare(
      `UPDATE live_utxos SET spent_seq = ? WHERE outref IN (${outRefs}) RETURNING outref, address`,
    ),
    unspendUtxoBatch: db.prepare(
      `UPDATE live_utxos SET spent_seq = NULL WHERE outref IN (${outRefs})`,
    ),
    insertTxBatch: db.prepare(
      `INSERT OR REPLACE INTO tx_inclusions (tx_id, header_hash, seq) VALUES ${repeatedTuple("(?, ?, ?)", PROJECTION_BULK_CHUNK_ROWS)}`,
    ),
    insertTxBodyBatch: db.prepare(
      `INSERT OR REPLACE INTO tx_bodies (seq, tx_id, tx_cbor) VALUES ${repeatedTuple("(?, ?, ?)", PROJECTION_BULK_CHUNK_ROWS)}`,
    ),
  };
};

/**
 * Extracts the bech32/hex address from canonical Midgard output CBOR without
 * parsing multi-asset value maps, inline datums, or reference scripts, caching
 * repeated address encodings across a block.
 */
export const extractOutputAddressFast = (
  outputBuf: Buffer,
  addrCache: Map<string, string>,
): string => {
  try {
    const map = readCborMapHeader(outputBuf, 0, "output");
    if (map.length >= 1) {
      const key = readCborUnsigned(outputBuf, map.nextOffset, "output.key");
      if (key.value === 0n) {
        const rawAddr = readCborBytes(
          outputBuf,
          key.nextOffset,
          "output.address",
        );
        const cacheKey = rawAddr.value.toString("hex");
        const cached = addrCache.get(cacheKey);
        if (cached !== undefined) return cached;
        const encoded = encodeMidgardAddressText(rawAddr.value);
        if (addrCache.size < MAX_ADDRESS_CACHE_ENTRIES) {
          addrCache.set(cacheKey, encoded);
        }
        return encoded;
      }
    }
  } catch {
    // Fall back to full output decode for non-standard/fallback test fixtures.
  }
  return encodeMidgardAddressText(decodeMidgardTxOutput(outputBuf).address);
};

export const decodeProducedRowsSorted = (
  produced: ReadonlyMap<string, Buffer>,
): Readonly<{ rows: LiveUtxoRow[]; outRefs: Buffer[] }> => {
  const count = produced.size;
  const rows = new Array<LiveUtxoRow>(count);
  const addrCache = new Map<string, string>();
  let idx = 0;
  for (const [outRefHex, outputBuf] of produced) {
    const outref = Buffer.from(outRefHex, "hex");
    rows[idx] = {
      outref,
      address: extractOutputAddressFast(outputBuf, addrCache),
      outputCbor: outputBuf,
    };
    idx += 1;
  }
  rows.sort((a, b) => Buffer.compare(a.outref, b.outref));
  const outRefs = new Array<Buffer>(count);
  for (let i = 0; i < count; i += 1) outRefs[i] = rows[i]!.outref;
  return { rows, outRefs };
};

const inOutRefChunks = (
  outRefs: readonly Buffer[],
  run: (chunk: readonly Buffer[]) => void,
): void => {
  // Unbound parameters in the final IN list are NULL and match no outref.
  for (let i = 0; i < outRefs.length; i += PROJECTION_BULK_CHUNK_ROWS) {
    run(outRefs.slice(i, i + PROJECTION_BULK_CHUNK_ROWS));
  }
};

export const bulkSpendUtxos = (
  bulk: ProjectionBulkStmts,
  outRefs: readonly Buffer[],
  spentSeq: number,
  trackAddressMap: Map<string, string> | undefined,
): void =>
  inOutRefChunks(outRefs, (chunk) => {
    if (trackAddressMap === undefined) {
      bulk.spendUtxoBatch.run(spentSeq, ...chunk);
      return;
    }
    for (const row of bulk.spendUtxoBatch.all(spentSeq, ...chunk)) {
      trackAddressMap.set(
        toBuffer(row.outref).toString("hex"),
        String(row.address),
      );
    }
  });

export const bulkUnspendUtxos = (
  bulk: ProjectionBulkStmts,
  outRefs: readonly Buffer[],
): void =>
  inOutRefChunks(outRefs, (chunk) => {
    bulk.unspendUtxoBatch.run(...chunk);
  });

export const bulkDeleteUtxos = (
  bulk: ProjectionBulkStmts,
  outRefs: readonly Buffer[],
): void =>
  inOutRefChunks(outRefs, (chunk) => {
    bulk.deleteUtxoBatch.run(...chunk);
  });

export const bulkUpsertUtxos = (
  bulk: ProjectionBulkStmts,
  single: StatementSync,
  rows: readonly LiveUtxoRow[],
  producedSeq: number,
): void => {
  const total = rows.length;
  let offset = 0;
  if (total >= PROJECTION_BULK_CHUNK_ROWS) {
    const params = new Array<SQLInputValue>(PROJECTION_BULK_CHUNK_ROWS * 4);
    while (offset + PROJECTION_BULK_CHUNK_ROWS <= total) {
      for (let i = 0; i < PROJECTION_BULK_CHUNK_ROWS; i += 1) {
        const row = rows[offset + i]!;
        const base = i * 4;
        params[base] = row.outref;
        params[base + 1] = row.address;
        params[base + 2] = row.outputCbor;
        params[base + 3] = producedSeq;
      }
      bulk.upsertUtxoBatch.run(...params);
      offset += PROJECTION_BULK_CHUNK_ROWS;
    }
  }
  for (; offset < total; offset += 1) {
    const row = rows[offset]!;
    single.run(row.outref, row.address, row.outputCbor, producedSeq);
  }
};

export type ProjectionBlock = Omit<ReplicaAppliedBlock, "ledger" | "view"> & {
  readonly view: Pick<ReplicaAppliedBlock["view"], "deposits" | "withdrawals">;
};

export type PreparedTxRow = Readonly<{
  txIdBuf: Buffer;
  txCborBuf: Buffer;
}>;

export type PreparedBlockWriteData = Readonly<{
  headerHashBuf: Buffer;
  parentHashBuf: Buffer;
  utxosRootBuf: Buffer;
  depositsRootBuf: Buffer;
  withdrawalsRootBuf: Buffer;
  forcedTransactionsRootBuf: Buffer;
  endTimeMs: number;
  producedRows: readonly LiveUtxoRow[];
  producedOutRefsBlob: Buffer;
  spentOutRefs: readonly Buffer[];
  txRows: readonly PreparedTxRow[];
  headerCbor: Buffer;
  blobs: readonly Readonly<{ blob: Buffer; blobId: Buffer }>[];
}>;

/**
 * Decodes, converts hex strings, and sorts B-tree keys outside the SQLite
 * write transaction so the write lock is held only during bulk SQLite I/O.
 */
export const prepareBlockWriteData = (
  block: ProjectionBlock,
): PreparedBlockWriteData => {
  const { rows: producedRows, outRefs: producedOutRefs } =
    decodeProducedRowsSorted(block.produced);
  const producedOutRefsBlob = encodeOutRefList(producedOutRefs);

  const spentOutRefs = Array.from(block.spent, (outRefHex) =>
    Buffer.from(outRefHex, "hex"),
  );
  spentOutRefs.sort(Buffer.compare);

  // The DA view already orders transaction preimages by transaction id.
  const txRows = new Array<PreparedTxRow>(block.transactions.length);
  for (let i = 0; i < block.transactions.length; i += 1) {
    const [txIdHex, txCborHex] = block.transactions[i]!;
    txRows[i] = {
      txIdBuf: Buffer.from(txIdHex, "hex"),
      txCborBuf: Buffer.from(txCborHex, "hex"),
    };
  }

  const blobs = splitDaBlockBytes(block.payloadEnvelopeCbor).map((blob) => ({
    blob,
    blobId: daBlobId(blob),
  }));
  return {
    headerHashBuf: Buffer.from(block.headerHash, "hex"),
    parentHashBuf: Buffer.from(block.prevHeaderHash, "hex"),
    utxosRootBuf: Buffer.from(block.header.utxosRoot, "hex"),
    depositsRootBuf: Buffer.from(block.header.depositsRoot, "hex"),
    withdrawalsRootBuf: Buffer.from(block.header.withdrawalsRoot, "hex"),
    forcedTransactionsRootBuf: Buffer.from(
      block.header.forcedTransactionsRoot,
      "hex",
    ),
    endTimeMs: Number(block.header.endTime),
    producedRows,
    producedOutRefsBlob,
    spentOutRefs,
    txRows,
    headerCbor: encodeHeaderCbor(block.header),
    blobs,
  };
};

export const bulkInsertTxs = (
  bulk: ProjectionBulkStmts,
  single: Pick<ProjectionWriteStmts, "insertTx" | "insertTxBody">,
  txRows: readonly PreparedTxRow[],
  headerHashBuf: Buffer,
  seq: number,
): void => {
  const total = txRows.length;
  let offset = 0;
  if (total >= PROJECTION_BULK_CHUNK_ROWS) {
    const params = new Array<SQLInputValue>(PROJECTION_BULK_CHUNK_ROWS * 3);
    const bodyParams = new Array<SQLInputValue>(PROJECTION_BULK_CHUNK_ROWS * 3);
    for (let i = 0; i < PROJECTION_BULK_CHUNK_ROWS; i += 1) {
      params[i * 3 + 1] = headerHashBuf;
      params[i * 3 + 2] = seq;
      bodyParams[i * 3] = seq;
    }
    while (offset + PROJECTION_BULK_CHUNK_ROWS <= total) {
      for (let i = 0; i < PROJECTION_BULK_CHUNK_ROWS; i += 1) {
        const row = txRows[offset + i]!;
        const base = i * 3;
        params[base] = row.txIdBuf;
        bodyParams[base + 1] = row.txIdBuf;
        bodyParams[base + 2] = row.txCborBuf;
      }
      bulk.insertTxBatch.run(...params);
      bulk.insertTxBodyBatch.run(...bodyParams);
      offset += PROJECTION_BULK_CHUNK_ROWS;
    }
  }
  for (; offset < total; offset += 1) {
    const row = txRows[offset]!;
    single.insertTx.run(row.txIdBuf, headerHashBuf, seq);
    single.insertTxBody.run(seq, row.txIdBuf, row.txCborBuf);
  }
};

export const writeBlockMetadataAndEvents = (
  stmts: ProjectionWriteStmts,
  block: ProjectionBlock,
  prepared: PreparedBlockWriteData,
  seq: number,
  spentAddrByOutRef: ReadonlyMap<string, string> | undefined,
  retention: Readonly<{
    archive: boolean;
    retainedDaPayloadBlocks: number;
    eventRetentionMs: number;
  }>,
): void => {
  const { headerHashBuf, endTimeMs } = prepared;
  const l2Count = block.txIds.length;
  const depCount = block.depositIds.length;
  const wdCount = block.withdrawalIds.length;
  const forcedCount = block.forcedTxIds.length;
  stmts.insertBlock.run(
    headerHashBuf,
    prepared.parentHashBuf,
    prepared.utxosRootBuf,
    prepared.depositsRootBuf,
    prepared.withdrawalsRootBuf,
    prepared.forcedTransactionsRootBuf,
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
  if (
    stmts.insertAddressHistory !== undefined &&
    spentAddrByOutRef !== undefined
  ) {
    const intraOutAddr = new Map<string, string>();
    for (let i = 0; i < prepared.txRows.length; i += 1) {
      const { txIdBuf, txCborBuf } = prepared.txRows[i]!;
      const addresses = collectTxAddresses(
        txIdBuf,
        txCborBuf,
        spentAddrByOutRef,
        intraOutAddr,
      );
      for (const address of addresses) {
        stmts.insertAddressHistory.run(address, txIdBuf, headerHashBuf);
      }
    }
  }
  insertBlockEvents(
    stmts.insertDeposit,
    block.view.deposits,
    headerHashBuf,
    endTimeMs,
    seq,
  );
  insertBlockEvents(
    stmts.insertWithdrawal,
    block.view.withdrawals,
    headerHashBuf,
    endTimeMs,
    seq,
  );
  for (const [position, { blob, blobId }] of prepared.blobs.entries()) {
    stmts.insertRetainedBlob.run(
      headerHashBuf,
      position,
      position === 0 ? prepared.headerCbor : null,
      blobId,
      blob,
      seq,
    );
  }
  if (!retention.archive) {
    const daFloor = seq - retention.retainedDaPayloadBlocks;
    if (daFloor > 0) stmts.pruneRetainedBlobsBelowSeq.run(daFloor);
    const eventCutoffMs = endTimeMs - retention.eventRetentionMs;
    if (eventCutoffMs > 0) {
      // Never below finality, however long that takes.
      const txFloor = stmts.selectLastFinalSeqBefore.get(eventCutoffMs)?.seq;
      if (txFloor !== undefined) {
        stmts.pruneTxsBelowSeq.run(txFloor);
        stmts.pruneTxBodiesBelowSeq.run(txFloor);
        stmts.setMeta.run("tx_pruned_seq", String(txFloor));
      }
      stmts.pruneDepositsBeforeEndTime.run(eventCutoffMs);
      stmts.pruneWithdrawalsBeforeEndTime.run(eventCutoffMs);
    }
  }
};
