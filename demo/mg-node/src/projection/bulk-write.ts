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

/** Rows per multi-row prepared SQLite statement (64 * 4 = 256 bind params). */
export const PROJECTION_BULK_CHUNK_ROWS = 64;

/** Threshold of mutated rows after which a non-blocking PASSIVE WAL checkpoint runs. */
export const WAL_PASSIVE_CHECKPOINT_ROW_THRESHOLD = 4_000;

/** WAL file size cap (64 MiB) applied after passive checkpoints. */
export const PROJECTION_WAL_JOURNAL_SIZE_LIMIT_BYTES = 64 * 1024 * 1024;

const MAX_ADDRESS_CACHE_ENTRIES = 65_536;

export type ProjectionBulkStmts = Readonly<{
  upsertUtxoBatch: StatementSync;
  deleteUtxoBatch: StatementSync;
  deleteUtxoReturningBatch: StatementSync;
  insertTxBatch: StatementSync;
}>;

const repeatedTuple = (tuple: string, count: number): string =>
  Array.from({ length: count }, () => tuple).join(", ");

const repeatedPlaceholders = (count: number): string =>
  Array.from({ length: count }, () => "?").join(", ");

export const prepareBulkWriteStmts = (
  db: DatabaseSync,
): ProjectionBulkStmts => ({
  upsertUtxoBatch: db.prepare(
    `INSERT OR REPLACE INTO live_utxos (outref, address, output_cbor) VALUES ${repeatedTuple("(?, ?, ?)", PROJECTION_BULK_CHUNK_ROWS)}`,
  ),
  deleteUtxoBatch: db.prepare(
    `DELETE FROM live_utxos WHERE outref IN (${repeatedPlaceholders(PROJECTION_BULK_CHUNK_ROWS)})`,
  ),
  deleteUtxoReturningBatch: db.prepare(
    `DELETE FROM live_utxos WHERE outref IN (${repeatedPlaceholders(PROJECTION_BULK_CHUNK_ROWS)}) RETURNING outref, address, output_cbor`,
  ),
  insertTxBatch: db.prepare(
    `INSERT OR REPLACE INTO tx_inclusions (tx_id, header_hash, tx_cbor, seq) VALUES ${repeatedTuple("(?, ?, ?, ?)", PROJECTION_BULK_CHUNK_ROWS)}`,
  ),
});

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

export const bulkDeleteSpentUtxos = (
  bulk: ProjectionBulkStmts,
  single: StatementSync,
  spentOutRefs: readonly Buffer[],
  trackAddressMap: Map<string, string> | undefined,
): LiveUtxoRow[] => {
  const spentRows: LiveUtxoRow[] = [];
  const total = spentOutRefs.length;
  let offset = 0;
  if (total >= PROJECTION_BULK_CHUNK_ROWS) {
    const params = new Array<SQLInputValue>(PROJECTION_BULK_CHUNK_ROWS);
    while (offset + PROJECTION_BULK_CHUNK_ROWS <= total) {
      for (let i = 0; i < PROJECTION_BULK_CHUNK_ROWS; i += 1) {
        params[i] = spentOutRefs[offset + i]!;
      }
      const returned = bulk.deleteUtxoReturningBatch.all(...params) as {
        outref: Uint8Array;
        address: string;
        output_cbor: Uint8Array;
      }[];
      for (let i = 0; i < returned.length; i += 1) {
        const existing = returned[i]!;
        const outref = toBuffer(existing.outref);
        const address = String(existing.address);
        spentRows.push({
          outref,
          address,
          outputCbor: toBuffer(existing.output_cbor),
        });
        if (trackAddressMap !== undefined) {
          trackAddressMap.set(outref.toString("hex"), address);
        }
      }
      offset += PROJECTION_BULK_CHUNK_ROWS;
    }
  }
  for (; offset < total; offset += 1) {
    const existing = single.get(spentOutRefs[offset]!) as
      | { outref: Uint8Array; address: string; output_cbor: Uint8Array }
      | undefined;
    if (existing !== undefined) {
      const outref = toBuffer(existing.outref);
      const address = String(existing.address);
      spentRows.push({
        outref,
        address,
        outputCbor: toBuffer(existing.output_cbor),
      });
      if (trackAddressMap !== undefined) {
        trackAddressMap.set(outref.toString("hex"), address);
      }
    }
  }
  return spentRows;
};

export const bulkDeleteUtxos = (
  bulk: ProjectionBulkStmts,
  single: StatementSync,
  outRefs: readonly Buffer[],
): void => {
  const total = outRefs.length;
  let offset = 0;
  if (total >= PROJECTION_BULK_CHUNK_ROWS) {
    const params = new Array<SQLInputValue>(PROJECTION_BULK_CHUNK_ROWS);
    while (offset + PROJECTION_BULK_CHUNK_ROWS <= total) {
      for (let i = 0; i < PROJECTION_BULK_CHUNK_ROWS; i += 1) {
        params[i] = outRefs[offset + i]!;
      }
      bulk.deleteUtxoBatch.run(...params);
      offset += PROJECTION_BULK_CHUNK_ROWS;
    }
  }
  for (; offset < total; offset += 1) {
    single.run(outRefs[offset]!);
  }
};

export const bulkUpsertUtxos = (
  bulk: ProjectionBulkStmts,
  single: StatementSync,
  rows: readonly LiveUtxoRow[],
): void => {
  const total = rows.length;
  let offset = 0;
  if (total >= PROJECTION_BULK_CHUNK_ROWS) {
    const params = new Array<SQLInputValue>(PROJECTION_BULK_CHUNK_ROWS * 3);
    while (offset + PROJECTION_BULK_CHUNK_ROWS <= total) {
      for (let i = 0; i < PROJECTION_BULK_CHUNK_ROWS; i += 1) {
        const row = rows[offset + i]!;
        const base = i * 3;
        params[base] = row.outref;
        params[base + 1] = row.address;
        params[base + 2] = row.outputCbor;
      }
      bulk.upsertUtxoBatch.run(...params);
      offset += PROJECTION_BULK_CHUNK_ROWS;
    }
  }
  for (; offset < total; offset += 1) {
    const row = rows[offset]!;
    single.run(row.outref, row.address, row.outputCbor);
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
  sortedTxRows: readonly PreparedTxRow[];
  headerCbor: Buffer;
  blobs: readonly Readonly<{ blob: Buffer; blobId: Buffer }>[];
}>;

/**
 * Decodes, converts hex strings, and sorts B-tree keys outside the SQLite
 * write transaction so the write lock is held only during bulk SQLite I/O.
 */
export const prepareBlockWriteData = (
  block: ProjectionBlock,
  indexHistory: boolean,
): PreparedBlockWriteData => {
  const { rows: producedRows, outRefs: producedOutRefs } =
    decodeProducedRowsSorted(block.produced);
  const producedOutRefsBlob = encodeOutRefList(producedOutRefs);

  const spentOutRefs = Array.from(block.spent, (outRefHex) =>
    Buffer.from(outRefHex, "hex"),
  );
  spentOutRefs.sort(Buffer.compare);

  const txRows = new Array<PreparedTxRow>(block.transactions.length);
  for (let i = 0; i < block.transactions.length; i += 1) {
    const [txIdHex, txCborHex] = block.transactions[i]!;
    txRows[i] = {
      txIdBuf: Buffer.from(txIdHex, "hex"),
      txCborBuf: Buffer.from(txCborHex, "hex"),
    };
  }
  const sortedTxRows = indexHistory ? [...txRows] : txRows;
  sortedTxRows.sort((a, b) => Buffer.compare(a.txIdBuf, b.txIdBuf));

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
    sortedTxRows,
    headerCbor: encodeHeaderCbor(block.header),
    blobs,
  };
};

export const bulkInsertTxInclusions = (
  bulk: ProjectionBulkStmts,
  single: StatementSync,
  txRows: readonly PreparedTxRow[],
  headerHashBuf: Buffer,
  seq: number,
): void => {
  const total = txRows.length;
  let offset = 0;
  if (total >= PROJECTION_BULK_CHUNK_ROWS) {
    const params = new Array<SQLInputValue>(PROJECTION_BULK_CHUNK_ROWS * 4);
    for (let i = 0; i < PROJECTION_BULK_CHUNK_ROWS; i += 1) {
      params[i * 4 + 1] = headerHashBuf;
      params[i * 4 + 3] = seq;
    }
    while (offset + PROJECTION_BULK_CHUNK_ROWS <= total) {
      for (let i = 0; i < PROJECTION_BULK_CHUNK_ROWS; i += 1) {
        const row = txRows[offset + i]!;
        const base = i * 4;
        params[base] = row.txIdBuf;
        params[base + 2] = row.txCborBuf;
      }
      bulk.insertTxBatch.run(...params);
      offset += PROJECTION_BULK_CHUNK_ROWS;
    }
  }
  for (; offset < total; offset += 1) {
    const row = txRows[offset]!;
    single.run(row.txIdBuf, headerHashBuf, row.txCborBuf, seq);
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
    txRetentionBlocks: number;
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
    const txFloor = seq - retention.txRetentionBlocks;
    if (txFloor > 0) stmts.pruneTxsBelowSeq.run(txFloor);
    const daFloor = seq - retention.retainedDaPayloadBlocks;
    if (daFloor > 0) stmts.pruneRetainedBlobsBelowSeq.run(daFloor);
    const eventCutoffMs = endTimeMs - retention.eventRetentionMs;
    if (eventCutoffMs > 0) {
      stmts.pruneDepositsBeforeEndTime.run(eventCutoffMs);
      stmts.pruneWithdrawalsBeforeEndTime.run(eventCutoffMs);
    }
  }
};
