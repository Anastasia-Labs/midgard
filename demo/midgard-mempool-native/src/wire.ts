import type {
  AdmitBatchOptions,
  AdmitBatchResult,
  AdmitStatus,
  AdmitTxResult,
  EvictedTx,
  EvictionResult,
  ForeignBlockReconcileInput,
  ForeignBlockReconcileResult,
  SelectedTx,
  SubmitSource,
  TxAdmissionInput,
  UtxoEntry,
  WalAppendTxRecord,
} from "./types.js";

export const WAL_FRAME_MAGIC = 0x5245_4331;
export const WAL_FRAME_HEADER_BYTES = 16;
export const WAL_RECORD_TYPE_APPEND_TX = 1;
const BATCH_FLAG_ALL_OR_NOTHING = 1;

const CASTAGNOLI_POLY = 0x82f6_3b78;
const CRC32C_TABLE = (() => {
  const table = new Uint32Array(256);
  for (let i = 0; i < 256; i += 1) {
    let c = i >>> 0;
    for (let bit = 0; bit < 8; bit += 1) {
      c = (c & 1) !== 0 ? (c >>> 1) ^ CASTAGNOLI_POLY : c >>> 1;
    }
    table[i] = c >>> 0;
  }
  return table;
})();

/** Computes CRC32C (Castagnoli) over `bytes`, optionally continuing `prevCrc`. */
export const crc32c = (bytes: Uint8Array, prevCrc = 0): number => {
  let c = ~prevCrc >>> 0;
  for (let i = 0; i < bytes.length; i += 1) {
    c = (c >>> 8) ^ CRC32C_TABLE[(c ^ bytes[i]!) & 0xff]!;
  }
  return ~c >>> 0;
};

const encodeSubmitSource = (source: SubmitSource): number =>
  source === "native" ? 0 : 1;

const decodeSubmitSource = (code: number): SubmitSource => {
  if (code === 0) return "native";
  if (code === 1) return "peer";
  throw new RangeError(`Invalid submit source byte ${code}`);
};

const decodeAdmitStatus = (code: number): AdmitStatus => {
  switch (code) {
    case 0:
      return "accepted";
    case 1:
      return "duplicate_tx";
    case 2:
      return "double_spend";
    case 3:
      return "missing_input";
    case 4:
      return "invalid_tx";
    case 5:
      return "batch_aborted";
    default:
      throw new RangeError(`Unknown admit status code ${code}`);
  }
};

export const packAdmitBatch = (
  txs: readonly TxAdmissionInput[],
  options?: AdmitBatchOptions,
): Uint8Array => {
  let totalBytes = 5;
  for (const tx of txs) {
    if (tx.txId.byteLength !== 32) {
      throw new RangeError(`txId must be 32 bytes, got ${tx.txId.byteLength}`);
    }
    totalBytes += 1 + 8 + 8 + 8 + 32 + 4 + tx.txCbor.byteLength + 4 + 4;
    for (const outref of tx.spentOutrefs) {
      totalBytes += 4 + outref.byteLength;
    }
    for (const entry of tx.producedOutputs) {
      totalBytes += 4 + entry.outref.byteLength + 4 + entry.output.byteLength;
    }
  }

  const buf = new Uint8Array(totalBytes);
  const view = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  let pos = 0;
  buf[pos] = options?.allOrNothing ? BATCH_FLAG_ALL_OR_NOTHING : 0;
  pos += 1;
  view.setUint32(pos, txs.length, true);
  pos += 4;

  for (const tx of txs) {
    buf[pos] = encodeSubmitSource(tx.submitSource);
    pos += 1;
    view.setBigUint64(pos, tx.fee, true);
    pos += 8;
    view.setBigUint64(pos, tx.exUnitsMem, true);
    pos += 8;
    view.setBigUint64(pos, tx.exUnitsSteps, true);
    pos += 8;
    buf.set(tx.txId, pos);
    pos += 32;
    view.setUint32(pos, tx.txCbor.byteLength, true);
    pos += 4;
    buf.set(tx.txCbor, pos);
    pos += tx.txCbor.byteLength;

    view.setUint32(pos, tx.spentOutrefs.length, true);
    pos += 4;
    for (const outref of tx.spentOutrefs) {
      view.setUint32(pos, outref.byteLength, true);
      pos += 4;
      buf.set(outref, pos);
      pos += outref.byteLength;
    }

    view.setUint32(pos, tx.producedOutputs.length, true);
    pos += 4;
    for (const entry of tx.producedOutputs) {
      view.setUint32(pos, entry.outref.byteLength, true);
      pos += 4;
      buf.set(entry.outref, pos);
      pos += entry.outref.byteLength;
      view.setUint32(pos, entry.output.byteLength, true);
      pos += 4;
      buf.set(entry.output, pos);
      pos += entry.output.byteLength;
    }
  }
  return buf;
};

export const unpackAdmitBatchResult = (buf: Uint8Array): AdmitBatchResult => {
  if (buf.byteLength < 28) {
    throw new RangeError(
      `AdmitBatchResult buffer truncated: ${buf.byteLength}`,
    );
  }
  const view = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  const count = view.getUint32(0, true);
  const acceptedCount = view.getUint32(4, true);
  const rejectedCount = view.getUint32(8, true);
  const firstAcceptSeq = view.getBigUint64(12, true);
  const lastAcceptSeq = view.getBigUint64(20, true);
  const results: AdmitTxResult[] = [];
  let pos = 28;
  for (let i = 0; i < count; i += 1) {
    const status = decodeAdmitStatus(buf[pos]!);
    const acceptSeq = view.getBigUint64(pos + 1, true);
    pos += 9;
    results.push({ status, acceptSeq });
  }
  return {
    results,
    acceptedCount,
    rejectedCount,
    firstAcceptSeq,
    lastAcceptSeq,
  };
};

export const packForeignReconcile = (
  input: ForeignBlockReconcileInput,
): Uint8Array => {
  const produced = input.producedBaseUtxos ?? [];
  let totalBytes = 4 + input.includedTxIds.length * 32 + 4 + 4;
  for (const txId of input.includedTxIds) {
    if (txId.byteLength !== 32) {
      throw new RangeError(`included txId must be 32 bytes`);
    }
  }
  for (const outref of input.conflictSpentOutrefs) {
    totalBytes += 4 + outref.byteLength;
  }
  for (const entry of produced) {
    totalBytes += 4 + entry.outref.byteLength + 4 + entry.output.byteLength;
  }

  const buf = new Uint8Array(totalBytes);
  const view = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  let pos = 0;
  view.setUint32(pos, input.includedTxIds.length, true);
  pos += 4;
  for (const txId of input.includedTxIds) {
    buf.set(txId, pos);
    pos += 32;
  }
  view.setUint32(pos, input.conflictSpentOutrefs.length, true);
  pos += 4;
  for (const outref of input.conflictSpentOutrefs) {
    view.setUint32(pos, outref.byteLength, true);
    pos += 4;
    buf.set(outref, pos);
    pos += outref.byteLength;
  }
  view.setUint32(pos, produced.length, true);
  pos += 4;
  for (const entry of produced) {
    view.setUint32(pos, entry.outref.byteLength, true);
    pos += 4;
    buf.set(entry.outref, pos);
    pos += entry.outref.byteLength;
    view.setUint32(pos, entry.output.byteLength, true);
    pos += 4;
    buf.set(entry.output, pos);
    pos += entry.output.byteLength;
  }
  return buf;
};

export const unpackForeignReconcileResult = (
  buf: Uint8Array,
): ForeignBlockReconcileResult => {
  const view = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  let pos = 0;
  const includedCount = view.getUint32(pos, true);
  pos += 4;
  const includedRemoved: Uint8Array[] = [];
  for (let i = 0; i < includedCount; i += 1) {
    includedRemoved.push(buf.slice(pos, pos + 32));
    pos += 32;
  }
  const conflictCount = view.getUint32(pos, true);
  pos += 4;
  const conflictedEvicted: Uint8Array[] = [];
  for (let i = 0; i < conflictCount; i += 1) {
    conflictedEvicted.push(buf.slice(pos, pos + 32));
    pos += 32;
  }
  const survivingCount = view.getBigUint64(pos, true);
  return { includedRemoved, conflictedEvicted, survivingCount };
};

export const unpackSelectedBatch = (buf: Uint8Array): SelectedTx[] => {
  const view = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  let pos = 0;
  const count = view.getUint32(pos, true);
  pos += 4;
  const out: SelectedTx[] = [];
  for (let i = 0; i < count; i += 1) {
    const acceptSeq = view.getBigUint64(pos, true);
    pos += 8;
    const txId = buf.slice(pos, pos + 32);
    pos += 32;
    const submitSource = decodeSubmitSource(buf[pos]!);
    pos += 1;
    const fee = view.getBigUint64(pos, true);
    pos += 8;
    const exUnitsMem = view.getBigUint64(pos, true);
    pos += 8;
    const exUnitsSteps = view.getBigUint64(pos, true);
    pos += 8;
    const weight = view.getBigUint64(pos, true);
    pos += 8;
    const txBytes = view.getBigUint64(pos, true);
    pos += 8;
    const cborLen = view.getUint32(pos, true);
    pos += 4;
    const txCbor = cborLen > 0 ? buf.slice(pos, pos + cborLen) : null;
    pos += cborLen;
    const parentCount = view.getUint32(pos, true);
    pos += 4;
    const parentSeqs: bigint[] = [];
    for (let p = 0; p < parentCount; p += 1) {
      parentSeqs.push(view.getBigUint64(pos, true));
      pos += 8;
    }
    out.push({
      acceptSeq,
      txId,
      submitSource,
      fee,
      exUnitsMem,
      exUnitsSteps,
      weight,
      txBytes,
      txCbor,
      parentSeqs,
    });
  }
  return out;
};

export const unpackEvictionResult = (buf: Uint8Array): EvictionResult => {
  const view = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  let pos = 0;
  const count = view.getUint32(pos, true);
  pos += 4;
  const freedBytes = view.getBigUint64(pos, true);
  pos += 8;
  const remainingCount = view.getBigUint64(pos, true);
  pos += 8;
  const evicted: EvictedTx[] = [];
  for (let i = 0; i < count; i += 1) {
    const acceptSeq = view.getBigUint64(pos, true);
    pos += 8;
    const txId = buf.slice(pos, pos + 32);
    pos += 32;
    evicted.push({ acceptSeq, txId });
  }
  return { evicted, freedBytes, remainingCount };
};

export const packUtxoList = (utxos: readonly UtxoEntry[]): Uint8Array => {
  let totalBytes = 4;
  for (const entry of utxos) {
    totalBytes += 4 + entry.outref.byteLength + 4 + entry.output.byteLength;
  }
  const buf = new Uint8Array(totalBytes);
  const view = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  let pos = 0;
  view.setUint32(pos, utxos.length, true);
  pos += 4;
  for (const entry of utxos) {
    view.setUint32(pos, entry.outref.byteLength, true);
    pos += 4;
    buf.set(entry.outref, pos);
    pos += entry.outref.byteLength;
    view.setUint32(pos, entry.output.byteLength, true);
    pos += 4;
    buf.set(entry.output, pos);
    pos += entry.output.byteLength;
  }
  return buf;
};

export const packOutrefList = (outrefs: readonly Uint8Array[]): Uint8Array => {
  let totalBytes = 4;
  for (const outref of outrefs) {
    totalBytes += 4 + outref.byteLength;
  }
  const buf = new Uint8Array(totalBytes);
  const view = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  let pos = 0;
  view.setUint32(pos, outrefs.length, true);
  pos += 4;
  for (const outref of outrefs) {
    view.setUint32(pos, outref.byteLength, true);
    pos += 4;
    buf.set(outref, pos);
    pos += outref.byteLength;
  }
  return buf;
};

/**
 * Validates CRC32C checksums and decodes raw WAL `AppendTx` frames streamed by
 * `readWalRange` (ready for cursor replication consumers).
 */
export const decodeWalFrames = (buf: Uint8Array): WalAppendTxRecord[] => {
  const view = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  const records: WalAppendTxRecord[] = [];
  let pos = 0;

  while (pos < buf.byteLength) {
    if (pos + WAL_FRAME_HEADER_BYTES > buf.byteLength) {
      throw new RangeError(`Truncated WAL frame header at offset ${pos}`);
    }
    const magic = view.getUint32(pos, true);
    if (magic !== WAL_FRAME_MAGIC) {
      throw new Error(
        `Invalid WAL frame magic 0x${magic.toString(16)} at offset ${pos}`,
      );
    }
    const recordType = buf[pos + 4]!;
    const payloadLen = view.getUint32(pos + 8, true);
    const storedCrc = view.getUint32(pos + 12, true);
    const payloadStart = pos + WAL_FRAME_HEADER_BYTES;
    const payloadEnd = payloadStart + payloadLen;
    if (payloadEnd > buf.byteLength) {
      throw new RangeError(`Truncated WAL frame payload at offset ${pos}`);
    }
    const headerCrc = crc32c(buf.subarray(pos + 4, pos + 12));
    const actualCrc = crc32c(buf.subarray(payloadStart, payloadEnd), headerCrc);
    if (actualCrc !== storedCrc) {
      throw new Error(
        `WAL frame CRC32C mismatch at offset ${pos}: expected 0x${storedCrc.toString(16)}, got 0x${actualCrc.toString(16)}`,
      );
    }
    if (recordType !== WAL_RECORD_TYPE_APPEND_TX) {
      pos = payloadEnd;
      continue;
    }

    let p = payloadStart;
    const acceptSeq = view.getBigUint64(p, true);
    p += 8;
    const submitSource = decodeSubmitSource(buf[p]!);
    p += 1;
    const fee = view.getBigUint64(p, true);
    p += 8;
    const exUnitsMem = view.getBigUint64(p, true);
    p += 8;
    const exUnitsSteps = view.getBigUint64(p, true);
    p += 8;
    const txId = buf.slice(p, p + 32);
    p += 32;
    const cborLen = view.getUint32(p, true);
    p += 4;
    const txCbor = buf.slice(p, p + cborLen);
    p += cborLen;
    const spentCount = view.getUint32(p, true);
    p += 4;
    const spentOutrefs: Uint8Array[] = [];
    for (let i = 0; i < spentCount; i += 1) {
      const len = view.getUint32(p, true);
      p += 4;
      spentOutrefs.push(buf.slice(p, p + len));
      p += len;
    }
    const producedCount = view.getUint32(p, true);
    p += 4;
    const producedOutputs: UtxoEntry[] = [];
    for (let i = 0; i < producedCount; i += 1) {
      const outrefLen = view.getUint32(p, true);
      p += 4;
      const outref = buf.slice(p, p + outrefLen);
      p += outrefLen;
      const outputLen = view.getUint32(p, true);
      p += 4;
      const output = buf.slice(p, p + outputLen);
      p += outputLen;
      producedOutputs.push({ outref, output });
    }
    if (p !== payloadEnd) {
      throw new Error(`WAL frame trailing bytes at offset ${pos}`);
    }
    records.push({
      acceptSeq,
      submitSource,
      fee,
      exUnitsMem,
      exUnitsSteps,
      txId,
      txCbor,
      spentOutrefs,
      producedOutputs,
    });
    pos = payloadEnd;
  }

  return records;
};
