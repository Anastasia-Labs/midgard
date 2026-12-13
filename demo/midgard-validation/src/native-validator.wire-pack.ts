import type { RejectedTx } from "./types.js";

export type NativeTxInput = {
  readonly sourceKind?: "normal" | "forced";
  readonly expectedTxId?: Uint8Array;
  readonly txCbor: Uint8Array;
};

export type NativeBlockEventInput = NativeTxInput & {
  readonly expectedL2SourceValue?: Uint8Array;
};

export type NativeUtxoEntry = readonly [
  outRefKey: Uint8Array,
  outputCbor: Uint8Array,
];

export type NativeScriptExUnits = {
  readonly cpu: bigint;
  readonly mem: bigint;
};

export type NativeStatelessItemResult =
  | {
      readonly ok: true;
      readonly txId: Buffer;
      readonly fee: bigint;
      readonly validityIntervalEnd?: bigint;
      readonly requiresLocalScriptDiscovery: boolean;
      readonly hasHeldOutputFault: boolean;
      readonly spendInputCount: number;
      readonly referenceInputCount: number;
      readonly outputCount: number;
      readonly spendOutRefs?: readonly Buffer[];
      readonly referenceOutRefs?: readonly Buffer[];
    }
  | {
      readonly ok: false;
      readonly rejection: RejectedTx;
    };

export type NativeExtractedOutRefs =
  | {
      readonly ok: true;
      readonly spendOutRefs: readonly Buffer[];
      readonly referenceOutRefs: readonly Buffer[];
      readonly outputCount: number;
    }
  | { readonly ok: false };

export type NativeStatefulAccepted = {
  readonly inputIndex: number;
  readonly txId: Buffer;
  readonly fee: bigint;
  readonly scriptExUnits: readonly NativeScriptExUnits[];
};

export type NativeStatefulRejected = {
  readonly inputIndex: number;
  readonly rejection: RejectedTx;
};

export type NativeStatefulBatchResult = {
  readonly accepted: readonly NativeStatefulAccepted[];
  readonly rejected: readonly NativeStatefulRejected[];
  readonly totalFees: bigint;
  readonly totalCpu: bigint;
  readonly totalMem: bigint;
  readonly deletedOutRefs?: readonly Buffer[];
  readonly upsertedUtxos?: readonly NativeUtxoEntry[];
};

export type NativeBlockEventVerdict =
  | {
      readonly eventIndex: number;
      readonly ok: true;
      readonly txId: Buffer;
      readonly fee: bigint;
      readonly scriptExUnits: readonly NativeScriptExUnits[];
    }
  | {
      readonly eventIndex: number;
      readonly ok: false;
      readonly rejection: RejectedTx;
      /** An actual interrupted CEK run, never script preparation or transport loss. */
      readonly cekUnavailable?: Error;
    };

export type NativeBlockStepDelta = {
  readonly eventIndex: number;
  readonly deletedOutRefs: readonly Buffer[];
  readonly insertedUtxos: readonly (readonly [
    outRef: Buffer,
    output: Buffer,
  ])[];
};

export type NativeBlockReplayResult = {
  readonly blockOk: boolean;
  /** Strict, source-bound normal payments with every script executed. */
  readonly ordinaryPaymentsVerified: boolean;
  readonly firstNormalFaultIndex: number | null;
  readonly totalFees: bigint;
  readonly totalCpu: bigint;
  readonly totalMem: bigint;
  readonly verdicts: readonly NativeBlockEventVerdict[];
  readonly netDeletedOutRefs: readonly Buffer[];
  readonly netUpsertedUtxos: readonly NativeUtxoEntry[];
  readonly stepDeltas: readonly NativeBlockStepDelta[];
};

export const packTxBatch = (txs: readonly NativeTxInput[]): Buffer => {
  let totalBytes = 4;
  for (let i = 0; i < txs.length; i += 1) {
    const tx = txs[i]!;
    totalBytes +=
      1 + (tx.expectedTxId !== undefined ? 32 : 0) + 4 + tx.txCbor.byteLength;
  }
  const buf = Buffer.allocUnsafe(totalBytes);
  buf.writeUInt32LE(txs.length, 0);
  let cursor = 4;
  for (let i = 0; i < txs.length; i += 1) {
    const tx = txs[i]!;
    let flags = tx.sourceKind === "forced" ? 1 : 0;
    if (tx.expectedTxId !== undefined) {
      if (tx.expectedTxId.byteLength !== 32) {
        throw new Error(
          `expectedTxId at index ${i.toString()} must be 32 bytes`,
        );
      }
      flags |= 2;
    }
    buf[cursor++] = flags;
    if (tx.expectedTxId !== undefined) {
      buf.set(tx.expectedTxId, cursor);
      cursor += 32;
    }
    buf.writeUInt32LE(tx.txCbor.byteLength, cursor);
    cursor += 4;
    buf.set(tx.txCbor, cursor);
    cursor += tx.txCbor.byteLength;
  }
  return buf;
};

export const packUtxoSnapshot = (
  entries: Iterable<NativeUtxoEntry>,
): Buffer => {
  const list: readonly NativeUtxoEntry[] = Array.isArray(entries)
    ? (entries as readonly NativeUtxoEntry[])
    : [...entries];
  let totalBytes = 4;
  for (let i = 0; i < list.length; i += 1) {
    const [key, val] = list[i]!;
    totalBytes += 2 + key.byteLength + 4 + val.byteLength;
  }
  const buf = Buffer.allocUnsafe(totalBytes);
  buf.writeUInt32LE(list.length, 0);
  let cursor = 4;
  for (let i = 0; i < list.length; i += 1) {
    const [key, val] = list[i]!;
    buf.writeUInt16LE(key.byteLength, cursor);
    cursor += 2;
    buf.set(key, cursor);
    cursor += key.byteLength;
    buf.writeUInt32LE(val.byteLength, cursor);
    cursor += 4;
    buf.set(val, cursor);
    cursor += val.byteLength;
  }
  return buf;
};

export const packBlockEvents = (
  events: readonly NativeBlockEventInput[],
): Buffer => {
  let totalBytes = 4;
  for (let i = 0; i < events.length; i += 1) {
    const ev = events[i]!;
    totalBytes +=
      1 +
      (ev.expectedTxId !== undefined ? 32 : 0) +
      (ev.expectedL2SourceValue !== undefined
        ? 4 + ev.expectedL2SourceValue.byteLength
        : 0) +
      4 +
      ev.txCbor.byteLength;
  }
  const buf = Buffer.allocUnsafe(totalBytes);
  buf.writeUInt32LE(events.length, 0);
  let cursor = 4;
  for (let i = 0; i < events.length; i += 1) {
    const ev = events[i]!;
    let flags = ev.sourceKind === "forced" ? 1 : 0;
    if (ev.expectedTxId !== undefined) {
      if (ev.expectedTxId.byteLength !== 32) {
        throw new Error(
          `expectedTxId at index ${i.toString()} must be 32 bytes`,
        );
      }
      flags |= 2;
    }
    if (ev.expectedL2SourceValue !== undefined) flags |= 4;
    buf[cursor++] = flags;
    if (ev.expectedTxId !== undefined) {
      buf.set(ev.expectedTxId, cursor);
      cursor += 32;
    }
    if (ev.expectedL2SourceValue !== undefined) {
      buf.writeUInt32LE(ev.expectedL2SourceValue.byteLength, cursor);
      cursor += 4;
      buf.set(ev.expectedL2SourceValue, cursor);
      cursor += ev.expectedL2SourceValue.byteLength;
    }
    buf.writeUInt32LE(ev.txCbor.byteLength, cursor);
    cursor += 4;
    buf.set(ev.txCbor, cursor);
    cursor += ev.txCbor.byteLength;
  }
  return buf;
};
