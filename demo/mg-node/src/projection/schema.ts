import type { ReplicaHeadLevel } from "@al-ft/midgard-replica";

export const PROJECTION_SCHEMA_VERSION = "1";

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

export const PROJECTION_CORE_DDL = `
CREATE TABLE IF NOT EXISTS projection_meta (
  key TEXT PRIMARY KEY,
  value TEXT NOT NULL
);

CREATE TABLE IF NOT EXISTS live_utxos (
  outref BLOB PRIMARY KEY,
  address TEXT NOT NULL,
  tx_id BLOB NOT NULL,
  output_cbor BLOB NOT NULL,
  source_event_id BLOB
);
CREATE INDEX IF NOT EXISTS idx_live_utxos_address_outref
  ON live_utxos (address, outref);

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
  seq INTEGER NOT NULL
);
CREATE INDEX IF NOT EXISTS idx_block_deposits_header
  ON block_deposits (header_hash);
CREATE INDEX IF NOT EXISTS idx_block_deposits_seq
  ON block_deposits (seq);
`;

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

export const RETAINED_DA_PAYLOADS_DDL = `
CREATE TABLE IF NOT EXISTS retained_da_payloads (
  header_hash BLOB PRIMARY KEY,
  payload_sha256 BLOB NOT NULL,
  payload_cbor BLOB NOT NULL,
  seq INTEGER NOT NULL
);
CREATE INDEX IF NOT EXISTS idx_retained_da_payloads_seq
  ON retained_da_payloads (seq);
`;

export type LiveUtxoRow = Readonly<{
  outref: Buffer;
  address: string;
  txId: Buffer;
  outputCbor: Buffer;
  sourceEventId: Buffer | null;
}>;

/**
 * Compact length-prefixed binary encoding of `LiveUtxoRow[]` for `block_undo`.
 * Format: u32 count, then per row:
 *   u32 outrefLen | outref | u32 addrLen | addrUtf8 | u32 txIdLen | txId |
 *   u32 outputLen | outputCbor | u32 sourceEventLen (0 = null) | sourceEventId
 */
export const encodeUndoRows = (rows: readonly LiveUtxoRow[]): Buffer => {
  const addrBufs = rows.map((row) => Buffer.from(row.address, "utf8"));
  let totalBytes = 4;
  for (let i = 0; i < rows.length; i += 1) {
    const row = rows[i]!;
    totalBytes +=
      20 +
      row.outref.length +
      addrBufs[i]!.length +
      row.txId.length +
      row.outputCbor.length +
      (row.sourceEventId?.length ?? 0);
  }
  const out = Buffer.allocUnsafe(totalBytes);
  let offset = 0;
  out.writeUInt32BE(rows.length, offset);
  offset += 4;
  const writeChunk = (chunk: Buffer): void => {
    out.writeUInt32BE(chunk.length, offset);
    offset += 4;
    chunk.copy(out, offset);
    offset += chunk.length;
  };
  for (let i = 0; i < rows.length; i += 1) {
    const row = rows[i]!;
    writeChunk(row.outref);
    writeChunk(addrBufs[i]!);
    writeChunk(row.txId);
    writeChunk(row.outputCbor);
    if (row.sourceEventId === null) {
      out.writeUInt32BE(0, offset);
      offset += 4;
    } else {
      writeChunk(row.sourceEventId);
    }
  }
  return out;
};

export const decodeUndoRows = (blob: Uint8Array): readonly LiveUtxoRow[] => {
  const buf = Buffer.from(blob.buffer, blob.byteOffset, blob.byteLength);
  let offset = 0;
  const count = buf.readUInt32BE(offset);
  offset += 4;
  const rows: LiveUtxoRow[] = new Array(count);
  const readChunk = (): Buffer => {
    const len = buf.readUInt32BE(offset);
    offset += 4;
    const slice = Buffer.from(buf.subarray(offset, offset + len));
    offset += len;
    return slice;
  };
  for (let i = 0; i < count; i += 1) {
    const outref = readChunk();
    const addrLen = buf.readUInt32BE(offset);
    offset += 4;
    const address = buf.toString("utf8", offset, offset + addrLen);
    offset += addrLen;
    const txId = readChunk();
    const outputCbor = readChunk();
    const sourceLen = buf.readUInt32BE(offset);
    offset += 4;
    let sourceEventId: Buffer | null = null;
    if (sourceLen > 0) {
      sourceEventId = Buffer.from(buf.subarray(offset, offset + sourceLen));
      offset += sourceLen;
    }
    rows[i] = { outref, address, txId, outputCbor, sourceEventId };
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
  const buf = Buffer.from(blob.buffer, blob.byteOffset, blob.byteLength);
  let offset = 0;
  const count = buf.readUInt32BE(offset);
  offset += 4;
  const outRefs: Buffer[] = new Array(count);
  for (let i = 0; i < count; i += 1) {
    const len = buf.readUInt32BE(offset);
    offset += 4;
    outRefs[i] = Buffer.from(buf.subarray(offset, offset + len));
    offset += len;
  }
  return outRefs;
};
