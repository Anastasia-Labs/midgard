import {
  type DecodedMidgardAddress,
  decodeMidgardAddressBytes,
  decodeMidgardSpendInputItem,
  hashMidgardVersionedScript,
  type MidgardCredential,
  type MidgardTxOutput,
  type MidgardVersionedScript,
} from "@al-ft/midgard-core/codec";
import {
  type L1SlotConfig,
  l1SlotToPosixTimeMs,
} from "@al-ft/midgard-core/l1-slot-config";

import {
  encodeCardanoInteger,
  encodeSmallCborArgument,
} from "./cek-constant.semantic-data.js";
import type { MidgardLedgerRedeemer } from "./ledger-tx/types.js";
import type { MidgardScriptPurpose } from "./midgard-redeemers.js";
import type {
  ScriptContextAddressEncoding,
  ScriptContextView,
  ScriptMintValue,
} from "./script-context.js";

const CONSTR0_EMPTY = Buffer.from([0xd8, 0x79, 0x80]);
const CONSTR1_EMPTY = Buffer.from([0xd8, 0x7a, 0x80]);
const CONSTR2_EMPTY = Buffer.from([0xd8, 0x7b, 0x80]);
const CONSTR0_OPEN = Buffer.from([0xd8, 0x79, 0x9f]);
const CONSTR1_OPEN = Buffer.from([0xd8, 0x7a, 0x9f]);
const CONSTR2_OPEN = Buffer.from([0xd8, 0x7b, 0x9f]);
const CONSTR3_OPEN = Buffer.from([0xd8, 0x7c, 0x9f]);
const EMPTY_LIST = Buffer.from([0x80]);
const OPEN_LIST = Buffer.from([0x9f]);
const BREAK = Buffer.from([0xff]);
const EMPTY_MAP = Buffer.from([0xa0]);
const ZERO_INT = Buffer.from([0x00]);
/** Map entry key `h''` followed by single-entry map `{ h'': <coin> }`. */
const ADA_VALUE_ENTRY_PREFIX = Buffer.from([0x40, 0xa1, 0x40]);

type ResolvedInput = ScriptContextView["inputs"][number];

const versionedScriptHashCache = new WeakMap<MidgardVersionedScript, Buffer>();

const versionedScriptHashBytes = (script: MidgardVersionedScript): Buffer => {
  let cached = versionedScriptHashCache.get(script);
  if (cached === undefined) {
    cached = Buffer.from(hashMidgardVersionedScript(script), "hex");
    versionedScriptHashCache.set(script, cached);
  }
  return cached;
};

const compareHex = (left: string, right: string): number =>
  left < right ? -1 : left > right ? 1 : 0;

// Cardano orders its redeemer map by (tag, index), and Midgard's redeemer
// tags follow the same order: spend, mint, reward, then receiving.
export const compareRedeemerPointers = (
  left: ScriptContextView["redeemers"][number],
  right: ScriptContextView["redeemers"][number],
): number =>
  left.redeemer.tag - right.redeemer.tag ||
  (left.redeemer.index < right.redeemer.index
    ? -1
    : left.redeemer.index > right.redeemer.index
      ? 1
      : 0);

const OPEN_BYTES = Buffer.from([0x5f]);
/** Precomputed CBOR major-2 length headers for byte strings of length 0..64. */
const SMALL_BYTES_HEADER: readonly Buffer[] = Array.from(
  { length: 65 },
  (_, n) => (n < 24 ? Buffer.from([0x40 | n]) : Buffer.from([0x58, n])),
);

const writeBytes = (out: Uint8Array[], bytes: Uint8Array): void => {
  if (bytes.length <= 64) {
    out.push(SMALL_BYTES_HEADER[bytes.length]!, bytes);
    return;
  }
  out.push(OPEN_BYTES);
  for (let offset = 0; offset < bytes.length; offset += 64) {
    const chunk = bytes.subarray(offset, offset + 64);
    out.push(SMALL_BYTES_HEADER[chunk.length]!, chunk);
  }
  out.push(BREAK);
};

const writeHexBytes = (out: Uint8Array[], hex: string): void => {
  writeBytes(out, Buffer.from(hex, "hex"));
};

const writeCredential = (
  out: Uint8Array[],
  credential: MidgardCredential,
): void => {
  out.push(credential.kind === "PubKey" ? CONSTR0_OPEN : CONSTR1_OPEN);
  writeBytes(out, credential.hash);
  out.push(BREAK);
};

const writeAddress = (
  out: Uint8Array[],
  output: MidgardTxOutput,
  encoding: ScriptContextAddressEncoding,
  decodedAddress?: DecodedMidgardAddress,
): void => {
  const decoded = decodedAddress ?? decodeMidgardAddressBytes(output.address);
  out.push(
    encoding === "midgard" && decoded.protected ? CONSTR1_OPEN : CONSTR0_OPEN,
  );
  writeCredential(out, decoded.paymentCredential);
  if (decoded.stakeCredential === undefined) {
    out.push(CONSTR1_EMPTY);
  } else {
    out.push(CONSTR0_OPEN, CONSTR0_OPEN);
    writeCredential(out, decoded.stakeCredential);
    out.push(BREAK, BREAK);
  }
  out.push(BREAK);
};

const writeMultiAssetEntries = (
  out: Uint8Array[],
  assets: ScriptMintValue,
): void => {
  const policies =
    assets.size > 1
      ? [...assets.entries()].sort(([l], [r]) => compareHex(l, r))
      : assets.entries();
  for (const [policyId, names] of policies) {
    writeHexBytes(out, policyId);
    out.push(encodeSmallCborArgument(5, BigInt(names.size)));
    const entries =
      names.size > 1
        ? [...names.entries()].sort(([l], [r]) => compareHex(l, r))
        : names.entries();
    for (const [name, quantity] of entries) {
      writeHexBytes(out, name);
      out.push(encodeCardanoInteger(quantity));
    }
  }
};

const writeValue = (out: Uint8Array[], output: MidgardTxOutput): void => {
  const coin = output.value.lovelace;
  const hasCoin = coin !== 0n;
  const mapLength = (hasCoin ? 1 : 0) + output.value.assets.size;
  if (mapLength === 0) {
    out.push(EMPTY_MAP);
    return;
  }
  out.push(encodeSmallCborArgument(5, BigInt(mapLength)));
  if (hasCoin) out.push(ADA_VALUE_ENTRY_PREFIX, encodeCardanoInteger(coin));
  if (output.value.assets.size > 0) {
    writeMultiAssetEntries(out, output.value.assets);
  }
};

const writeMint = (out: Uint8Array[], mint: ScriptMintValue): void => {
  if (mint.size === 0) {
    out.push(EMPTY_MAP);
    return;
  }
  out.push(encodeSmallCborArgument(5, BigInt(mint.size)));
  writeMultiAssetEntries(out, mint);
};

const writeTxOut = (
  out: Uint8Array[],
  output: MidgardTxOutput,
  encoding: ScriptContextAddressEncoding,
  decodedAddress?: DecodedMidgardAddress,
): void => {
  out.push(CONSTR0_OPEN);
  writeAddress(out, output, encoding, decodedAddress);
  writeValue(out, output);
  if (output.datum === undefined) out.push(CONSTR0_EMPTY);
  // Inline datum CBOR is already canonical Aiken/CEK PlutusData; splice verbatim.
  else out.push(CONSTR2_OPEN, output.datum.cbor, BREAK);
  if (output.script_ref === undefined) {
    out.push(CONSTR1_EMPTY);
  } else {
    out.push(CONSTR0_OPEN);
    writeBytes(out, versionedScriptHashBytes(output.script_ref));
    out.push(BREAK);
  }
  out.push(BREAK);
};

const writeTxOutRef = (out: Uint8Array[], outRefHex: string): void => {
  const { txId, outputIndex } = decodeMidgardSpendInputItem(
    Buffer.from(outRefHex, "hex"),
  );
  out.push(CONSTR0_OPEN);
  writeBytes(out, txId);
  out.push(encodeCardanoInteger(BigInt(outputIndex)), BREAK);
};

const writeTxInputs = (
  out: Uint8Array[],
  inputs: readonly ResolvedInput[],
  encoding: ScriptContextAddressEncoding,
): void => {
  if (inputs.length === 0) {
    out.push(EMPTY_LIST);
    return;
  }
  out.push(OPEN_LIST);
  for (const input of inputs) {
    out.push(CONSTR0_OPEN);
    writeTxOutRef(out, input.outRefHex);
    writeTxOut(out, input.output, encoding, input.decodedAddress);
    out.push(BREAK);
  }
  out.push(BREAK);
};

const writeTxOutputs = (
  out: Uint8Array[],
  outputs: readonly MidgardTxOutput[],
  encoding: ScriptContextAddressEncoding,
): void => {
  if (outputs.length === 0) {
    out.push(EMPTY_LIST);
    return;
  }
  out.push(OPEN_LIST);
  for (const output of outputs) writeTxOut(out, output, encoding);
  out.push(BREAK);
};

const writeBound = (
  out: Uint8Array[],
  slotConfig: L1SlotConfig,
  slot: bigint | undefined,
  infEmpty: Buffer,
  finiteInclusive: Buffer,
): void => {
  if (slot === undefined) {
    out.push(CONSTR0_OPEN, infEmpty, CONSTR1_EMPTY, BREAK);
    return;
  }
  out.push(
    CONSTR0_OPEN,
    CONSTR1_OPEN,
    encodeCardanoInteger(l1SlotToPosixTimeMs(slotConfig, slot)),
    BREAK,
    finiteInclusive,
    BREAK,
  );
};

const writeValidRange = (out: Uint8Array[], view: ScriptContextView): void => {
  out.push(CONSTR0_OPEN);
  writeBound(
    out,
    view.l1SlotConfig,
    view.validityIntervalStart,
    CONSTR0_EMPTY,
    CONSTR1_EMPTY,
  );
  writeBound(
    out,
    view.l1SlotConfig,
    view.validityIntervalEnd,
    CONSTR2_EMPTY,
    CONSTR0_EMPTY,
  );
  out.push(BREAK);
};

const writeCardanoPurpose = (
  out: Uint8Array[],
  purpose: MidgardScriptPurpose,
): void => {
  if (purpose.kind === "mint") {
    out.push(CONSTR0_OPEN);
    writeHexBytes(out, purpose.policyId);
    out.push(BREAK);
  } else if (purpose.kind === "spend") {
    out.push(CONSTR1_OPEN);
    writeTxOutRef(out, purpose.outRefHex);
    out.push(BREAK);
  } else if (purpose.kind === "observe") {
    out.push(CONSTR2_OPEN, CONSTR1_OPEN);
    writeHexBytes(out, purpose.scriptHash);
    out.push(BREAK, BREAK);
  } else {
    throw new Error("Receiving scripts require MidgardV1 context");
  }
};

const writeMidgardPurpose = (
  out: Uint8Array[],
  purpose: MidgardScriptPurpose,
): void => {
  if (purpose.kind === "mint") {
    out.push(CONSTR0_OPEN);
    writeHexBytes(out, purpose.policyId);
  } else if (purpose.kind === "spend") {
    out.push(CONSTR1_OPEN);
    writeHexBytes(out, purpose.scriptHash);
    writeTxOutRef(out, purpose.outRefHex);
  } else {
    out.push(purpose.kind === "observe" ? CONSTR2_OPEN : CONSTR3_OPEN);
    writeHexBytes(out, purpose.scriptHash);
  }
  out.push(BREAK);
};

const writeRedeemers = (
  out: Uint8Array[],
  redeemers: ScriptContextView["redeemers"],
  encoding: ScriptContextAddressEncoding,
): void => {
  const sorted =
    redeemers.length > 1
      ? [...redeemers].sort(compareRedeemerPointers)
      : redeemers;
  const entries =
    encoding === "cardano"
      ? sorted.filter((entry) => entry.purpose.kind !== "receive")
      : sorted;
  if (entries.length === 0) {
    out.push(EMPTY_MAP);
    return;
  }
  out.push(encodeSmallCborArgument(5, BigInt(entries.length)));
  for (let i = 0; i < entries.length; i += 1) {
    const entry = entries[i]!;
    if (encoding === "cardano") writeCardanoPurpose(out, entry.purpose);
    else writeMidgardPurpose(out, entry.purpose);
    // Redeemer Data CBOR is already canonical Aiken/CEK PlutusData; splice verbatim.
    out.push(entry.redeemer.dataCbor);
  }
};

const writeWithdrawals = (
  out: Uint8Array[],
  observers: ScriptContextView["observers"],
): void => {
  if (observers.length === 0) {
    out.push(EMPTY_MAP);
    return;
  }
  const sorted = observers.length > 1 ? [...observers].sort() : observers;
  out.push(encodeSmallCborArgument(5, BigInt(sorted.length)));
  for (let i = 0; i < sorted.length; i += 1) {
    out.push(CONSTR1_OPEN);
    writeHexBytes(out, sorted[i]!);
    out.push(BREAK, ZERO_INT);
  }
};

const writeHexBytesList = (
  out: Uint8Array[],
  values: Iterable<string>,
): void => {
  const sorted = [...values].sort();
  if (sorted.length === 0) {
    out.push(EMPTY_LIST);
    return;
  }
  out.push(OPEN_LIST);
  for (let i = 0; i < sorted.length; i += 1) writeHexBytes(out, sorted[i]!);
  out.push(BREAK);
};

type CachedEncodedView = {
  plutusV3TxInfoCbor?: Buffer;
  midgardTxInfoCbor?: Buffer;
  inlineDatumCborByOutRef?: Map<string, Buffer | undefined>;
};

const cachedEncodedViews = new WeakMap<ScriptContextView, CachedEncodedView>();

const getEncodedViewCache = (view: ScriptContextView): CachedEncodedView => {
  let entry = cachedEncodedViews.get(view);
  if (entry === undefined) cachedEncodedViews.set(view, (entry = {}));
  return entry;
};

const spendInlineDatumCbor = (
  view: ScriptContextView,
  outRefHex: string,
): Buffer | undefined => {
  const cache = getEncodedViewCache(view);
  if (cache.inlineDatumCborByOutRef === undefined) {
    const byOutRef = new Map<string, Buffer | undefined>();
    for (const input of view.inputs) {
      byOutRef.set(input.outRefHex, input.output.datum?.cbor);
    }
    cache.inlineDatumCborByOutRef = byOutRef;
  }
  return cache.inlineDatumCborByOutRef.get(outRefHex);
};

export const encodePlutusV3TxInfoCbor = (view: ScriptContextView): Buffer => {
  const cache = getEncodedViewCache(view);
  if (cache.plutusV3TxInfoCbor !== undefined) return cache.plutusV3TxInfoCbor;
  const out: Uint8Array[] = [CONSTR0_OPEN];
  writeTxInputs(out, view.inputs, "cardano");
  writeTxInputs(out, view.referenceInputs, "cardano");
  writeTxOutputs(out, view.outputs, "cardano");
  out.push(encodeCardanoInteger(view.fee));
  writeMint(out, view.mint);
  out.push(EMPTY_LIST);
  writeWithdrawals(out, view.observers);
  writeValidRange(out, view);
  writeHexBytesList(out, view.signatories);
  writeRedeemers(out, view.redeemers, "cardano");
  out.push(EMPTY_MAP);
  writeBytes(out, view.txId);
  out.push(EMPTY_MAP, EMPTY_LIST, CONSTR1_EMPTY, CONSTR1_EMPTY, BREAK);
  return (cache.plutusV3TxInfoCbor = Buffer.concat(out));
};

export const encodeMidgardTxInfoCbor = (view: ScriptContextView): Buffer => {
  const cache = getEncodedViewCache(view);
  if (cache.midgardTxInfoCbor !== undefined) return cache.midgardTxInfoCbor;
  const out: Uint8Array[] = [CONSTR0_OPEN];
  writeTxInputs(out, view.inputs, "midgard");
  writeTxInputs(out, view.referenceInputs, "midgard");
  writeTxOutputs(out, view.outputs, "midgard");
  out.push(encodeCardanoInteger(view.fee));
  writeValidRange(out, view);
  writeHexBytesList(out, view.observers);
  writeHexBytesList(out, view.signatories);
  writeMint(out, view.mint);
  writeRedeemers(out, view.redeemers, "midgard");
  writeBytes(out, view.txId);
  out.push(BREAK);
  return (cache.midgardTxInfoCbor = Buffer.concat(out));
};

export const encodePlutusV3ScriptInfoCbor = (
  view: ScriptContextView,
  purpose: MidgardScriptPurpose,
): Buffer => {
  const out: Uint8Array[] = [];
  if (purpose.kind === "spend") {
    out.push(CONSTR1_OPEN);
    writeTxOutRef(out, purpose.outRefHex);
    const datumCbor = spendInlineDatumCbor(view, purpose.outRefHex);
    if (datumCbor === undefined) out.push(CONSTR1_EMPTY);
    else out.push(CONSTR0_OPEN, datumCbor, BREAK);
    out.push(BREAK);
  } else {
    writeCardanoPurpose(out, purpose);
  }
  return Buffer.concat(out);
};

export const encodeMidgardScriptInfoCbor = (
  purpose: MidgardScriptPurpose,
): Buffer => {
  const out: Uint8Array[] = [];
  writeMidgardPurpose(out, purpose);
  return Buffer.concat(out);
};

export const encodePlutusV3ScriptContextCbor = (
  view: ScriptContextView,
  purpose: MidgardScriptPurpose,
  redeemer: MidgardLedgerRedeemer,
): Buffer =>
  Buffer.concat([
    CONSTR0_OPEN,
    encodePlutusV3TxInfoCbor(view),
    redeemer.dataCbor,
    encodePlutusV3ScriptInfoCbor(view, purpose),
    BREAK,
  ]);

export const encodeMidgardScriptContextCbor = (
  view: ScriptContextView,
  purpose: MidgardScriptPurpose,
  redeemer: MidgardLedgerRedeemer,
): Buffer =>
  Buffer.concat([
    CONSTR0_OPEN,
    encodeMidgardTxInfoCbor(view),
    redeemer.dataCbor,
    encodeMidgardScriptInfoCbor(purpose),
    BREAK,
  ]);
