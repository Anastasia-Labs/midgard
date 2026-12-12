import type { DatabaseSync } from "node:sqlite";

import type { ReplicaHeadLevel } from "@al-ft/midgard-replica";

export const PROJECTION_SCHEMA_VERSION = "3";

export const HEAD_LEVEL_RANK: Readonly<Record<ReplicaHeadLevel, number>> = {
  landed: 0,
  safe: 1,
  merged: 2,
  final: 3,
};

export const isReplicaHeadLevel = (value: unknown): value is ReplicaHeadLevel =>
  value === "landed" ||
  value === "safe" ||
  value === "merged" ||
  value === "final";

/** 36-byte keyset cursor: 8-byte big-endian epoch-ms + 28-byte header_hash. */
export const RECENT_BLOCK_CURSOR_BYTES = 36;

export const encodeRecentBlockCursor = (row: {
  readonly endTimeMs: number;
  readonly headerHash: Buffer;
}): Buffer => {
  const cursor = Buffer.allocUnsafe(RECENT_BLOCK_CURSOR_BYTES);
  cursor.writeBigInt64BE(BigInt(row.endTimeMs), 0);
  row.headerHash.copy(cursor, 8, 0, 28);
  return cursor;
};

export const decodeRecentBlockCursor = (
  cursor: Buffer,
): Readonly<{ endTimeMs: number; headerHash: Buffer }> => {
  if (cursor.length !== RECENT_BLOCK_CURSOR_BYTES) {
    throw new Error("Recent block cursor must be 36 bytes");
  }
  const epochMsBigInt = cursor.readBigInt64BE(0);
  const endTimeMs = Number(epochMsBigInt);
  if (
    epochMsBigInt < 0n ||
    !Number.isSafeInteger(endTimeMs) ||
    Number.isNaN(new Date(endTimeMs).getTime())
  ) {
    throw new Error("Invalid recent block cursor timestamp");
  }
  return {
    endTimeMs,
    headerHash: cursor.subarray(8, RECENT_BLOCK_CURSOR_BYTES),
  };
};

export const LIVE_UTXO_COLUMNS = `(
  outref BLOB PRIMARY KEY,
  address TEXT NOT NULL,
  output_cbor BLOB NOT NULL
)`;
export const LIVE_UTXO_INDEX = `CREATE INDEX IF NOT EXISTS idx_live_utxos_address_outref
  ON live_utxos (address, outref);`;

export const PROJECTION_CORE_DDL = `
CREATE TABLE IF NOT EXISTS projection_meta (
  key TEXT PRIMARY KEY,
  value TEXT NOT NULL
);

CREATE TABLE IF NOT EXISTS live_utxos ${LIVE_UTXO_COLUMNS};
${LIVE_UTXO_INDEX}

CREATE TABLE IF NOT EXISTS block_undo (
  header_hash BLOB PRIMARY KEY,
  seq INTEGER NOT NULL,
  spent_utxos BLOB NOT NULL,
  produced_outrefs BLOB NOT NULL
);
CREATE INDEX IF NOT EXISTS idx_block_undo_seq
  ON block_undo (seq);

CREATE TABLE IF NOT EXISTS landed_blocks (
  header_hash BLOB PRIMARY KEY,
  parent_hash BLOB NOT NULL,
  utxos_root BLOB NOT NULL,
  deposits_root BLOB NOT NULL DEFAULT X'',
  withdrawals_root BLOB NOT NULL DEFAULT X'',
  forced_transactions_root BLOB NOT NULL DEFAULT X'',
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
  seq INTEGER NOT NULL
);
CREATE INDEX IF NOT EXISTS idx_landed_blocks_end_time_hash
  ON landed_blocks (end_time_ms DESC, header_hash DESC);
CREATE INDEX IF NOT EXISTS idx_landed_blocks_seq
  ON landed_blocks (seq DESC);

CREATE TABLE IF NOT EXISTS tx_inclusions (
  tx_id BLOB PRIMARY KEY,
  header_hash BLOB NOT NULL,
  tx_cbor BLOB NOT NULL,
  seq INTEGER NOT NULL
);
CREATE INDEX IF NOT EXISTS idx_tx_inclusions_header_tx
  ON tx_inclusions (header_hash, tx_id);
CREATE INDEX IF NOT EXISTS idx_tx_inclusions_seq
  ON tx_inclusions (seq);

CREATE TABLE IF NOT EXISTS block_deposits (
  event_id BLOB PRIMARY KEY,
  header_hash BLOB NOT NULL,
  deposit_info_cbor BLOB NOT NULL DEFAULT X'',
  end_time_ms INTEGER NOT NULL DEFAULT 0,
  seq INTEGER NOT NULL
);
CREATE INDEX IF NOT EXISTS idx_block_deposits_header
  ON block_deposits (header_hash);

CREATE TABLE IF NOT EXISTS block_withdrawals (
  event_id BLOB PRIMARY KEY,
  header_hash BLOB NOT NULL,
  withdrawal_info_cbor BLOB NOT NULL,
  end_time_ms INTEGER NOT NULL,
  seq INTEGER NOT NULL
);
CREATE INDEX IF NOT EXISTS idx_block_withdrawals_header
  ON block_withdrawals (header_hash);
CREATE INDEX IF NOT EXISTS idx_block_withdrawals_end_time
  ON block_withdrawals (end_time_ms);
`;

export const ensureProjectionSchemaUpgrades = (db: DatabaseSync): void => {
  const columnsOf = (table: string): ReadonlySet<string> => {
    const rows = db.prepare(`PRAGMA table_info(${table})`).all() as {
      name: string;
    }[];
    return new Set(rows.map((row) => row.name));
  };
  const landedCols = columnsOf("landed_blocks");
  if (!landedCols.has("deposits_root")) {
    db.exec(
      "ALTER TABLE landed_blocks ADD COLUMN deposits_root BLOB NOT NULL DEFAULT X''",
    );
  }
  if (!landedCols.has("withdrawals_root")) {
    db.exec(
      "ALTER TABLE landed_blocks ADD COLUMN withdrawals_root BLOB NOT NULL DEFAULT X''",
    );
  }
  if (!landedCols.has("forced_transactions_root")) {
    db.exec(
      "ALTER TABLE landed_blocks ADD COLUMN forced_transactions_root BLOB NOT NULL DEFAULT X''",
    );
  }
  const depositCols = columnsOf("block_deposits");
  if (!depositCols.has("deposit_info_cbor")) {
    db.exec(
      "ALTER TABLE block_deposits ADD COLUMN deposit_info_cbor BLOB NOT NULL DEFAULT X''",
    );
  }
  if (!depositCols.has("end_time_ms")) {
    db.exec(
      "ALTER TABLE block_deposits ADD COLUMN end_time_ms INTEGER NOT NULL DEFAULT 0",
    );
  }
  db.exec(
    "CREATE INDEX IF NOT EXISTS idx_block_deposits_end_time ON block_deposits (end_time_ms)",
  );
};

export const ADDRESS_HISTORY_DDL = `
CREATE TABLE IF NOT EXISTS address_history (
  address TEXT NOT NULL,
  tx_id BLOB NOT NULL,
  header_hash BLOB NOT NULL,
  PRIMARY KEY (address, tx_id)
);
CREATE INDEX IF NOT EXISTS idx_address_history_header
  ON address_history (header_hash);
`;

// The first blob carries the block header. The manifest reads only ids
// and sizes, and a blob lookup never loads the rest of the block.
export const RETAINED_DA_BLOBS_DDL = `
CREATE TABLE IF NOT EXISTS retained_da_blobs (
  header_hash BLOB NOT NULL,
  position INTEGER NOT NULL,
  header_cbor BLOB,
  blob_id BLOB NOT NULL,
  blob BLOB NOT NULL,
  seq INTEGER NOT NULL,
  PRIMARY KEY (header_hash, position)
);
CREATE INDEX IF NOT EXISTS idx_retained_da_blobs_id ON retained_da_blobs (blob_id);
CREATE INDEX IF NOT EXISTS idx_retained_da_blobs_seq ON retained_da_blobs (seq);
`;

export type LiveUtxoRow<Bytes extends Uint8Array = Buffer> = Readonly<{
  outref: Bytes;
  address: string;
  outputCbor: Bytes;
}>;

/**
 * Compact length-prefixed binary encoding of `LiveUtxoRow[]` for `block_undo`.
 * Format: u32 count, then per row:
 *   u32 outrefLen | outref | u32 addrLen | addrUtf8 | u32 outputLen | outputCbor
 */
export const encodeUndoRows = (
  rows: readonly LiveUtxoRow<Uint8Array>[],
): Buffer => {
  const addrLens = new Uint32Array(rows.length);
  let totalBytes = 4;
  for (let i = 0; i < rows.length; i += 1) {
    const row = rows[i]!;
    const addrLen = Buffer.byteLength(row.address, "utf8");
    addrLens[i] = addrLen;
    totalBytes += 12 + row.outref.length + addrLen + row.outputCbor.length;
  }
  const out = Buffer.allocUnsafe(totalBytes);
  let offset = 0;
  out.writeUInt32BE(rows.length, offset);
  offset += 4;
  for (let i = 0; i < rows.length; i += 1) {
    const row = rows[i]!;
    out.writeUInt32BE(row.outref.length, offset);
    offset += 4;
    out.set(row.outref, offset);
    offset += row.outref.length;
    const addrLen = addrLens[i]!;
    out.writeUInt32BE(addrLen, offset);
    offset += 4;
    out.write(row.address, offset, addrLen, "utf8");
    offset += addrLen;
    out.writeUInt32BE(row.outputCbor.length, offset);
    offset += 4;
    out.set(row.outputCbor, offset);
    offset += row.outputCbor.length;
  }
  return out;
};

export const decodeUndoRows = (blob: Uint8Array): readonly LiveUtxoRow[] => {
  const buf = Buffer.isBuffer(blob)
    ? blob
    : Buffer.from(blob.buffer, blob.byteOffset, blob.byteLength);
  let offset = 0;
  const count = buf.readUInt32BE(offset);
  offset += 4;
  const rows: LiveUtxoRow[] = new Array(count);
  const readChunk = (): Buffer => {
    const len = buf.readUInt32BE(offset);
    offset += 4;
    const slice = buf.subarray(offset, offset + len);
    offset += len;
    return slice;
  };
  for (let i = 0; i < count; i += 1) {
    const outref = readChunk();
    const addrLen = buf.readUInt32BE(offset);
    offset += 4;
    const address = buf.toString("utf8", offset, offset + addrLen);
    offset += addrLen;
    const outputCbor = readChunk();
    rows[i] = { outref, address, outputCbor };
  }
  return rows;
};

export const encodeOutRefList = (outRefs: readonly Buffer[]): Buffer => {
  let totalBytes = 4;
  for (const outRef of outRefs) totalBytes += 4 + outRef.length;
  const out = Buffer.allocUnsafe(totalBytes);
  let offset = 0;
  out.writeUInt32BE(outRefs.length, offset);
  offset += 4;
  for (const outRef of outRefs) {
    out.writeUInt32BE(outRef.length, offset);
    offset += 4;
    outRef.copy(out, offset);
    offset += outRef.length;
  }
  return out;
};

export const decodeOutRefList = (blob: Uint8Array): readonly Buffer[] => {
  const buf = Buffer.isBuffer(blob)
    ? blob
    : Buffer.from(blob.buffer, blob.byteOffset, blob.byteLength);
  let offset = 0;
  const count = buf.readUInt32BE(offset);
  offset += 4;
  const outRefs: Buffer[] = new Array(count);
  for (let i = 0; i < count; i += 1) {
    const len = buf.readUInt32BE(offset);
    offset += 4;
    outRefs[i] = buf.subarray(offset, offset + len);
    offset += len;
  }
  return outRefs;
};
