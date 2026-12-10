/**
 * The block replay's canonical encoders: transition-trace integers, phases,
 * event keys, steps and event-to-step values, a transaction-root value, and
 * the canonical phase order. The node's block builder and every replayer
 * (node foreign-block import, watcher ledger) share these.
 */

import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  deriveMidgardNativeTxProofSource,
  encodeCborBytes,
  encodeCborInteger,
  encodeCborTagRaw,
  type MidgardNativeTxFull,
  readCborArrayHeader,
  readCborBytes,
  readCborInteger,
  readCborTag,
} from "@al-ft/midgard-core/codec";
import { validateMidgardConsensusTx } from "@al-ft/midgard-core/consensus-validation";
import { normalizeHex } from "@al-ft/midgard-core/hex";
import type * as SDK from "@al-ft/midgard-sdk/core";

const encodeUnsignedBigEndian = (value: bigint): Buffer => {
  if (value <= 0n) return Buffer.from([0]);
  const bytes: number[] = [];
  for (let remaining = value; remaining > 0n; remaining >>= 8n) {
    bytes.push(Number(remaining & 0xffn));
  }
  bytes.reverse();
  return Buffer.from(bytes);
};

export const encodeTransitionIntegerCbor = (value: bigint): Buffer => {
  const magnitude = value >= 0n ? value : -1n - value;
  if (magnitude <= 0xffff_ffff_ffff_ffffn) {
    return encodeCborInteger(value);
  }
  return encodeCborTagRaw(
    value >= 0n ? 2n : 3n,
    encodeCborBytes(encodeUnsignedBigEndian(magnitude)),
  );
};

const encodeTransitionConstr = (
  alternative: 0 | 1 | 2 | 3,
  fields: readonly Buffer[],
): Buffer => {
  const tag = Buffer.from([0xd8, 0x79 + alternative]);
  return fields.length === 0
    ? Buffer.concat([tag, Buffer.from([0x80])])
    : Buffer.concat([tag, Buffer.from([0x9f]), ...fields, Buffer.from([0xff])]);
};

const encodeTransitionFixedBytes = (value: string, fieldName: string): Buffer =>
  encodeCborBytes(
    Buffer.from(normalizeHex(value, { fieldName, byteLength: 32 }), "hex"),
  );

const encodeTransitionOutputReference = (
  outputReference: SDK.OutputReference,
): Buffer =>
  encodeTransitionConstr(0, [
    encodeTransitionFixedBytes(
      outputReference.transactionId,
      "transition event transaction id",
    ),
    encodeTransitionIntegerCbor(outputReference.outputIndex),
  ]);

export const encodeTransitionPhaseCbor = (
  phase: SDK.TransitionPhase,
): Buffer => {
  switch (phase) {
    case "Withdrawal":
      return encodeTransitionConstr(0, []);
    case "ForcedTransaction":
      return encodeTransitionConstr(1, []);
    case "L2Transaction":
      return encodeTransitionConstr(2, []);
    case "Deposit":
      return encodeTransitionConstr(3, []);
  }
};

export const encodeTransitionEventKeyCbor = (
  eventKey: SDK.EventKey,
): Buffer => {
  if ("WithdrawalEventKey" in eventKey) {
    return encodeTransitionConstr(0, [
      encodeTransitionOutputReference(
        eventKey.WithdrawalEventKey.withdrawal_id,
      ),
    ]);
  }
  if ("ForcedTransactionEventKey" in eventKey) {
    return encodeTransitionConstr(1, [
      encodeTransitionOutputReference(
        eventKey.ForcedTransactionEventKey.tx_order_id,
      ),
    ]);
  }
  if ("L2TransactionEventKey" in eventKey) {
    return encodeTransitionConstr(2, [
      encodeTransitionFixedBytes(
        eventKey.L2TransactionEventKey.tx_id,
        "transition event transaction hash",
      ),
    ]);
  }
  return encodeTransitionConstr(3, [
    encodeTransitionOutputReference(eventKey.DepositEventKey.deposit_id),
  ]);
};

export const encodeTransitionStepCbor = (value: SDK.TransitionStep): Buffer =>
  encodeTransitionConstr(0, [
    encodeTransitionIntegerCbor(value.schema_version),
    encodeTransitionIntegerCbor(value.step_index),
    encodeTransitionEventKeyCbor(value.event_key),
    encodeTransitionPhaseCbor(value.phase),
    encodeTransitionFixedBytes(
      value.pre_utxos_root,
      "transition pre UTxO root",
    ),
    encodeTransitionFixedBytes(
      value.post_utxos_root,
      "transition post UTxO root",
    ),
    encodeTransitionIntegerCbor(value.pre_fees_collected),
    encodeTransitionIntegerCbor(value.post_fees_collected),
  ]);

export const encodeEventToStepValueCbor = (
  value: SDK.EventToStepValue,
): Buffer =>
  encodeTransitionConstr(0, [
    encodeTransitionIntegerCbor(value.step_index),
    encodeTransitionPhaseCbor(value.phase),
  ]);

/** The canonical order of a block's phases: withdrawals, forced
 * transactions, L2 transactions, then deposits. */
export const transitionPhaseRank = (phase: SDK.TransitionPhase): number => {
  switch (phase) {
    case "Withdrawal":
      return 0;
    case "ForcedTransaction":
      return 1;
    case "L2Transaction":
      return 2;
    case "Deposit":
      return 3;
  }
};

/** Encodes a byte buffer using Plutus Data chunked-bytes rules (>64B indefinite). */
const encodePlutusBytes = (bytes: Buffer): Buffer => {
  if (bytes.length <= 64) return encodeCborBytes(bytes);
  const chunks: Buffer[] = [Buffer.from([0x5f])];
  for (let offset = 0; offset < bytes.length; offset += 64) {
    chunks.push(encodeCborBytes(bytes.subarray(offset, offset + 64)));
  }
  chunks.push(Buffer.from([0xff]));
  return Buffer.concat(chunks);
};

const readPlutusInteger = (
  bytes: Buffer,
  offset: number,
): { readonly value: bigint; readonly nextOffset: number } => {
  const first = bytes[offset];
  if (first === undefined) throw new Error("Unexpected end of Plutus integer");
  const major = first >> 5;
  if (major === 0 || major === 1) {
    return readCborInteger(bytes, offset);
  }
  if (major === 6) {
    const tag = readCborTag(bytes, offset);
    if (tag.value !== 2n && tag.value !== 3n) {
      throw new Error(
        `Unexpected CBOR tag ${tag.value.toString()} in Plutus integer`,
      );
    }
    const mag = readPlutusBytes(bytes, tag.nextOffset);
    let value = 0n;
    for (const byte of mag.value) value = (value << 8n) | BigInt(byte);
    return {
      value: tag.value === 2n ? value : -1n - value,
      nextOffset: mag.nextOffset,
    };
  }
  throw new Error(`Expected Plutus integer at offset ${offset.toString()}`);
};

const readPlutusBytes = (
  bytes: Buffer,
  offset: number,
): { readonly value: Buffer; readonly nextOffset: number } => {
  const first = bytes[offset];
  if (first === undefined) throw new Error("Unexpected end of Plutus bytes");
  if (first === 0x5f) {
    const chunks: Buffer[] = [];
    let cursor = offset + 1;
    while (cursor < bytes.length && bytes[cursor] !== 0xff) {
      const chunk = readCborBytes(bytes, cursor);
      chunks.push(chunk.value);
      cursor = chunk.nextOffset;
    }
    if (bytes[cursor] !== 0xff)
      throw new Error("Unterminated indefinite Plutus byte string");
    return { value: Buffer.concat(chunks), nextOffset: cursor + 1 };
  }
  return readCborBytes(bytes, offset);
};

const readPlutusConstrHeader = (
  bytes: Buffer,
  offset: number,
): {
  readonly alternative: number;
  readonly length: number | undefined;
  readonly nextOffset: number;
} => {
  const tag = readCborTag(bytes, offset);
  let alternative: number;
  if (tag.value >= 121n && tag.value <= 127n) {
    alternative = Number(tag.value - 121n);
  } else if (tag.value >= 1280n && tag.value <= 1400n) {
    alternative = Number(tag.value - 1280n + 7n);
  } else {
    throw new Error(
      `Unsupported Plutus constructor tag ${tag.value.toString()}`,
    );
  }
  const arrByte = bytes[tag.nextOffset];
  if (arrByte === 0x9f) {
    return { alternative, length: undefined, nextOffset: tag.nextOffset + 1 };
  }
  const arr = readCborArrayHeader(bytes, tag.nextOffset);
  return { alternative, length: arr.length, nextOffset: arr.nextOffset };
};

const closePlutusConstr = (
  bytes: Buffer,
  offset: number,
  length: number | undefined,
  expectedFields: number,
): number => {
  if (length === undefined) {
    if (bytes[offset] !== 0xff)
      throw new Error("Expected indefinite Plutus Constr break byte");
    return offset + 1;
  }
  if (length !== expectedFields)
    throw new Error(
      `Expected ${expectedFields.toString()} Plutus Constr fields, got ${length.toString()}`,
    );
  return offset;
};

const readOutputReference = (
  bytes: Buffer,
  offset: number,
): { readonly value: SDK.OutputReference; readonly nextOffset: number } => {
  const header = readPlutusConstrHeader(bytes, offset);
  if (header.alternative !== 0)
    throw new Error("OutputReference must use constructor 0");
  const txId = readPlutusBytes(bytes, header.nextOffset);
  if (txId.value.length !== 32)
    throw new Error("OutputReference transactionId must be 32 bytes");
  const outputIndex = readPlutusInteger(bytes, txId.nextOffset);
  const nextOffset = closePlutusConstr(
    bytes,
    outputIndex.nextOffset,
    header.length,
    2,
  );
  return {
    value: {
      transactionId: txId.value.toString("hex"),
      outputIndex: outputIndex.value,
    },
    nextOffset,
  };
};

/** Pure-JS decoder for Plutus `OutputReference` CBOR hex (avoids CML WASM). */
export const decodeOutputReferenceCbor = (hex: string): SDK.OutputReference => {
  const bytes = Buffer.from(hex, "hex");
  const decoded = readOutputReference(bytes, 0);
  if (decoded.nextOffset !== bytes.length)
    throw new Error("Trailing bytes after OutputReference CBOR");
  return decoded.value;
};

const readTransitionEventKey = (
  bytes: Buffer,
  offset: number,
): { readonly value: SDK.EventKey; readonly nextOffset: number } => {
  const header = readPlutusConstrHeader(bytes, offset);
  if (header.alternative === 0) {
    const ref = readOutputReference(bytes, header.nextOffset);
    return {
      value: { WithdrawalEventKey: { withdrawal_id: ref.value } },
      nextOffset: closePlutusConstr(bytes, ref.nextOffset, header.length, 1),
    };
  }
  if (header.alternative === 1) {
    const ref = readOutputReference(bytes, header.nextOffset);
    return {
      value: { ForcedTransactionEventKey: { tx_order_id: ref.value } },
      nextOffset: closePlutusConstr(bytes, ref.nextOffset, header.length, 1),
    };
  }
  if (header.alternative === 2) {
    const txId = readPlutusBytes(bytes, header.nextOffset);
    if (txId.value.length !== 32)
      throw new Error("L2TransactionEventKey tx_id must be 32 bytes");
    return {
      value: { L2TransactionEventKey: { tx_id: txId.value.toString("hex") } },
      nextOffset: closePlutusConstr(bytes, txId.nextOffset, header.length, 1),
    };
  }
  if (header.alternative === 3) {
    const ref = readOutputReference(bytes, header.nextOffset);
    return {
      value: { DepositEventKey: { deposit_id: ref.value } },
      nextOffset: closePlutusConstr(bytes, ref.nextOffset, header.length, 1),
    };
  }
  throw new Error(
    `Unknown EventKey constructor ${header.alternative.toString()}`,
  );
};

const TRANSITION_PHASES: readonly SDK.TransitionPhase[] = [
  "Withdrawal",
  "ForcedTransaction",
  "L2Transaction",
  "Deposit",
];

/** Pure-JS decoder for Plutus `TransitionStep` CBOR hex (avoids CML WASM). */
export const decodeTransitionStepCbor = (hex: string): SDK.TransitionStep => {
  const bytes = Buffer.from(hex, "hex");
  const header = readPlutusConstrHeader(bytes, 0);
  if (header.alternative !== 0)
    throw new Error("TransitionStep must use constructor 0");
  const schemaVersion = readPlutusInteger(bytes, header.nextOffset);
  const stepIndex = readPlutusInteger(bytes, schemaVersion.nextOffset);
  const eventKey = readTransitionEventKey(bytes, stepIndex.nextOffset);
  const phaseHeader = readPlutusConstrHeader(bytes, eventKey.nextOffset);
  const phase = TRANSITION_PHASES[phaseHeader.alternative];
  if (phase === undefined)
    throw new Error(
      `Unknown TransitionPhase constructor ${phaseHeader.alternative.toString()}`,
    );
  const afterPhase = closePlutusConstr(
    bytes,
    phaseHeader.nextOffset,
    phaseHeader.length,
    0,
  );
  const preRoot = readPlutusBytes(bytes, afterPhase);
  if (preRoot.value.length !== 32)
    throw new Error("TransitionStep pre_utxos_root must be 32 bytes");
  const postRoot = readPlutusBytes(bytes, preRoot.nextOffset);
  if (postRoot.value.length !== 32)
    throw new Error("TransitionStep post_utxos_root must be 32 bytes");
  const preFees = readPlutusInteger(bytes, postRoot.nextOffset);
  const postFees = readPlutusInteger(bytes, preFees.nextOffset);
  const endOffset = closePlutusConstr(
    bytes,
    postFees.nextOffset,
    header.length,
    8,
  );
  if (endOffset !== bytes.length)
    throw new Error("Trailing bytes after TransitionStep CBOR");
  return {
    schema_version: schemaVersion.value,
    step_index: stepIndex.value,
    event_key: eventKey.value,
    phase,
    pre_utxos_root: preRoot.value.toString("hex"),
    post_utxos_root: postRoot.value.toString("hex"),
    pre_fees_collected: preFees.value,
    post_fees_collected: postFees.value,
  };
};

/**
 * The transaction-root value of `tx`, which must be the canonical decode of
 * transaction bytes that `validateMidgardConsensusTx` accepted under the V1
 * profile; `encodeTransactionRootValue` is that path from the bytes.
 * Encoded directly as canonical Aiken-serialised Plutus Data (no CML WASM).
 */
export const encodeValidatedTransactionRootValue = (
  tx: MidgardNativeTxFull,
  precomputedTxId?: Buffer,
): Buffer => {
  const source = deriveMidgardNativeTxProofSource(tx);
  const transactionId = precomputedTxId ?? computeMidgardNativeTxId(tx);
  return encodeTransitionConstr(0, [
    encodePlutusBytes(transactionId),
    encodeTransitionConstr(0, [
      encodePlutusBytes(source.compactCbor),
      encodePlutusBytes(source.witnessSetCompactCbor),
      encodePlutusBytes(source.fieldPreimageLengthsCbor),
    ]),
  ]);
};

export const encodeTransactionRootValue = (txCanonicalCbor: Buffer): Buffer => {
  const tx = decodeMidgardNativeTxFullFromCanonicalCbor(txCanonicalCbor);
  const violation = validateMidgardConsensusTx(tx, txCanonicalCbor.length);
  if (violation !== null) {
    throw new Error(
      `Refusing transaction outside the exact canonical V1 consensus profile: ${violation.code} ${violation.featureId} ${violation.detail}`,
    );
  }
  return encodeValidatedTransactionRootValue(tx);
};
