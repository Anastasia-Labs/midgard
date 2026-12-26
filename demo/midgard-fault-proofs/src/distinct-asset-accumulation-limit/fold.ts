/** Byte-level twin of the `distinctAssetAccumulationLimit` fold
 * (`distinct-asset-accumulation-limit/fold.ak`): the output count with its
 * resume points, each mint policy's declared asset count, and the entry
 * units of a bound transaction in the producer's fold order. */
import { decodeMidgardLedgerOutputCommitment } from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/fraud-proof";

import type { DirectScriptMaterial } from "../direct-script-derivation/material.js";
import { DISTINCT_ASSET_ACCUMULATION_LIMIT_CATEGORY_LABEL as LABEL } from "./contracts.js";

const MAX = SDK.DISTINCT_ASSET_ACCUMULATION_LIMIT_MAX_ENTRIES;

/** `OutputResumeV1`: the byte offset of the next policy key or asset name,
 * the policies not yet counted, the assets of the counted policy still to be
 * skipped, and the entries of this output already counted. */
export type OutputResume = Readonly<{
  offset: bigint;
  policies_remaining: bigint;
  assets_remaining: bigint;
  asset_index: bigint;
}>;

/** An output or mint item not in the shape the fold reads; the item
 * grammar or canonicality phases refuse it first. */
class UnreadableItem extends Error {}

const byteAt = (item: Uint8Array, offset: number): number => {
  const value = item[offset];
  if (value === undefined)
    throw new UnreadableItem(
      `${LABEL}: item read past its end at ${offset.toString()}`,
    );
  return value;
};

/** Exact twin of `CanonicalScan.pheadAtMajor`: canonical CBOR head at `offset`
 * of major type `major` (0 = uint, 2 = bytes, 5 = map), or `null`. */
const canonicalCborHeadAt = (
  bytes: Uint8Array,
  offset: number,
  major: 0 | 2 | 5,
): readonly [number, bigint] | null => {
  if (offset < 0 || offset >= bytes.length) return null;
  const additional = bytes[offset]! - major * 32;
  if (additional < 0 || additional > 27) return null;
  if (additional < 24) return [offset + 1, BigInt(additional)];
  if (additional === 24) {
    if (offset + 1 >= bytes.length) return null;
    const value = bytes[offset + 1]!;
    return value >= 24 ? [offset + 2, BigInt(value)] : null;
  }
  if (additional === 25) {
    if (offset + 2 >= bytes.length) return null;
    const high = bytes[offset + 1]!;
    if (high === 0) return null;
    return [offset + 3, BigInt(high * 256 + bytes[offset + 2]!)];
  }
  if (additional === 26) {
    if (offset + 4 >= bytes.length) return null;
    let value = 0n;
    for (let at = 1; at <= 4; at += 1)
      value = value * 256n + BigInt(bytes[offset + at]!);
    return value >= 65_536n ? [offset + 5, value] : null;
  }
  if (offset + 8 >= bytes.length) return null;
  let value = 0n;
  for (let at = 1; at <= 8; at += 1)
    value = value * 256n + BigInt(bytes[offset + at]!);
  return value >= 4_294_967_296n ? [offset + 9, value] : null;
};

/** `codec.decode_definite_map_header_at`: the offset after the header and
 * the declared entry count. */
export const definiteMapHeaderAt = (
  item: Uint8Array,
  offset: number,
): readonly [number, number] => {
  const tag = byteAt(item, offset);
  if (tag >= 0xa0 && tag <= 0xb7) return [offset + 1, tag - 0xa0];
  const width = { 0xb8: 1, 0xb9: 2, 0xba: 4 }[tag];
  if (width === undefined)
    throw new UnreadableItem(
      `${LABEL}: no definite map header at ${offset.toString()}`,
    );
  let count = 0;
  for (let at = 1; at <= width; at += 1)
    count = count * 256 + byteAt(item, offset + at);
  return [offset + 1 + width, count];
};

/** Exact twin of `daalOutputs`'s canonical output prefix check: returns the
 * resume point at the first policy of `item`, or `null` when malformed. */
export const tryOutputValueStart = (item: Uint8Array): OutputResume | null => {
  const itemLen = item.length;
  if (itemLen < 35) return null;
  const entries = item[0]! - 0xa0;
  if (entries < 2 || entries > 4 || item[1] !== 0 || item[2] !== 0x58)
    return null;
  const addrLen = item[3]!;
  const hdr = item[4]!;
  const valKeyOff = 4 + addrLen;
  const addrOk =
    addrLen === 29 ? hdr > 95 && hdr < 128 : addrLen === 57 && hdr < 64;
  if (
    !addrOk ||
    valKeyOff + 2 >= itemLen ||
    item[valKeyOff] !== 1 ||
    item[valKeyOff + 1] !== 0x82
  )
    return null;
  const coin = canonicalCborHeadAt(item, valKeyOff + 2, 0);
  if (coin === null) return null;
  const polMap = canonicalCborHeadAt(item, coin[0], 5);
  if (polMap === null) return null;
  const [mapOff, pols] = polMap;
  if (BigInt(mapOff) + pols * 33n > BigInt(itemLen)) return null;
  return {
    offset: BigInt(mapOff),
    policies_remaining: pols,
    assets_remaining: 0n,
    asset_index: 0n,
  };
};

/** The resume point at the first policy of a canonical output's value. */
export const outputValueStart = (item: Uint8Array): OutputResume => {
  const start = tryOutputValueStart(item);
  if (start === null)
    throw new UnreadableItem(`${LABEL}: output item prefix is not canonical`);
  return start;
};

export type OutputOutcome =
  | Readonly<{ kind: "counted"; entryCount: bigint; budget: bigint }>
  | Readonly<{ kind: "paused"; entryCount: bigint; resume: OutputResume }>
  | Readonly<{ kind: "crosses"; assetIndex: bigint }>
  | Readonly<{ kind: "malformed" }>;

/** `pcountOutputV1`: one budget unit per policy and per skipped asset; the
 * last policy's assets are never skipped. Returns `{ kind: "malformed" }` on
 * any malformed policy/asset encoding matching on-chain `onMalformed`. */
export const countOutput = (
  item: Uint8Array,
  start: OutputResume,
  startCount: bigint,
  startBudget: bigint,
): OutputOutcome => {
  let resume = start;
  let entryCount = startCount;
  let budget = startBudget;
  for (;;) {
    if (resume.assets_remaining === 0n) {
      if (resume.policies_remaining === 0n)
        return { kind: "counted", entryCount, budget };
      if (budget === 0n) return { kind: "paused", entryCount, resume };
      const offset = Number(resume.offset);
      if (
        offset + 30 >= item.length ||
        item[offset] !== 0x58 ||
        item[offset + 1] !== 0x1c
      )
        return { kind: "malformed" };
      const polHead = canonicalCborHeadAt(item, offset + 30, 5);
      if (polHead === null) return { kind: "malformed" };
      const [nextOff, entries] = polHead;
      if (entries <= 0n || BigInt(nextOff) + entries * 2n > BigInt(item.length))
        return { kind: "malformed" };
      if (entryCount + entries > MAX)
        return {
          kind: "crosses",
          assetIndex: resume.asset_index + MAX - entryCount,
        };
      entryCount += entries;
      budget -= 1n;
      if (resume.policies_remaining === 1n)
        return { kind: "counted", entryCount, budget };
      resume = {
        offset: BigInt(nextOff),
        policies_remaining: resume.policies_remaining - 1n,
        assets_remaining: entries,
        asset_index: resume.asset_index + entries,
      };
    } else {
      if (budget === 0n) return { kind: "paused", entryCount, resume };
      const nameHead = canonicalCborHeadAt(item, Number(resume.offset), 2);
      if (nameHead === null) return { kind: "malformed" };
      const [nameStart, nameLen] = nameHead;
      const qtyOff = BigInt(nameStart) + nameLen;
      if (nameLen > 32n || qtyOff >= BigInt(item.length))
        return { kind: "malformed" };
      const qtyHead = canonicalCborHeadAt(item, Number(qtyOff), 0);
      if (qtyHead === null) return { kind: "malformed" };
      const [nextOff, qty] = qtyHead;
      if (qty <= 0n || nextOff > item.length) return { kind: "malformed" };
      resume = {
        ...resume,
        offset: BigInt(nextOff),
        assets_remaining: resume.assets_remaining - 1n,
      };
      budget -= 1n;
    }
  }
};

/** Each policy's asset-map size, in the output's value order. */
export const outputPolicySizes = (item: Uint8Array): readonly bigint[] => {
  const sizes: bigint[] = [];
  let resume = outputValueStart(item);
  // One unit at a time: each counted policy adds its size to `asset_index`.
  let counted = 0n;
  while (resume.policies_remaining > 0n) {
    const outcome = countOutput(item, resume, 0n, 1n);
    if (outcome.kind === "malformed")
      throw new UnreadableItem(`${LABEL}: output value is not canonical`);
    if (outcome.kind === "crosses")
      throw new UnreadableItem(`${LABEL}: an output holds more than the bound`);
    if (outcome.kind === "counted") {
      sizes.push(outcome.entryCount);
      return sizes;
    }
    if (outcome.resume.asset_index !== resume.asset_index)
      sizes.push(outcome.resume.asset_index - counted);
    counted = outcome.resume.asset_index;
    resume = outcome.resume;
  }
  return sizes;
};

/** Exact twin of `ppolicyHeaderV1Total` over the 41-byte mint item prefix;
 * returns `null` when malformed. */
export const tryMintDeclaredCount = (item: Uint8Array): bigint | null => {
  const prefix = item.subarray(0, Math.min(item.length, 41));
  if (
    prefix.length < 33 ||
    prefix[0] !== 0x82 ||
    prefix[1] !== 0x58 ||
    prefix[2] !== 0x1c
  )
    return null;
  const head = canonicalCborHeadAt(prefix, 31, 5);
  if (head === null) return null;
  const [assetsOff, declaredCount] = head;
  if (
    declaredCount <= 0n ||
    declaredCount >= 4_294_967_296n ||
    assetsOff >= prefix.length
  )
    return null;
  return declaredCount;
};

/** `policy_header_v1(...).declared_count`: a mint item is a pair of a
 * 28-byte policy and its asset map. */
export const mintDeclaredCount = (item: Uint8Array): bigint => {
  const declared = tryMintDeclaredCount(item);
  if (declared === null)
    throw new UnreadableItem(`${LABEL}: mint item header is not canonical`);
  return declared;
};

/** A spent input's ledger descriptor under the event pre-root; `undefined`
 * when the pre-state holds none. */
export const spentDescriptor = (
  material: DirectScriptMaterial,
  item: Uint8Array,
): Buffer | undefined =>
  material.resolvedInputs.byKey.get(Buffer.from(item).toString("hex"))?.leaf;

/** The spent input's schedule position: its field-0 ordinal plus the
 * reference inputs ordered strictly below it by item bytes. */
export const inputScheduleIndex = (
  material: DirectScriptMaterial,
  ordinal: number,
): bigint => {
  const item = material.fields[0]![ordinal]!;
  return BigInt(
    ordinal +
      material.fields[1]!.filter((reference) => reference.compare(item) < 0)
        .length,
  );
};

export type DistinctAssetFoldOutcome =
  | Readonly<{ kind: "unopened" }>
  | Readonly<{ kind: "malformed" }>
  | Readonly<{ kind: "crossing"; crossing: SDK.ValueFaultPosition | null }>;

/** Exact twin of the on-chain fold order (inputs -> outputs -> mint): stops on
 * the first crossing or the first malformed output/mint item. */
export const distinctAssetFoldOutcome = (
  material: DirectScriptMaterial,
): DistinctAssetFoldOutcome => {
  let entryCount = 0n;
  for (const [ordinal, item] of material.fields[0]!.entries()) {
    const descriptor = spentDescriptor(material, item);
    if (descriptor === undefined) return { kind: "unopened" };
    const entries = BigInt(
      decodeMidgardLedgerOutputCommitment(descriptor).assetCount,
    );
    if (entryCount + entries > MAX)
      return {
        kind: "crossing",
        crossing: {
          kind: "input",
          inputIndex: inputScheduleIndex(material, ordinal),
          assetIndex: MAX - entryCount,
        },
      };
    entryCount += entries;
  }
  const wholeOutput = 1n << 62n;
  for (const [outputIndex, item] of material.fields[2]!.entries()) {
    const start = tryOutputValueStart(item);
    if (start === null) return { kind: "malformed" };
    const outcome = countOutput(item, start, entryCount, wholeOutput);
    if (outcome.kind === "malformed") return { kind: "malformed" };
    if (outcome.kind === "crosses")
      return {
        kind: "crossing",
        crossing: {
          kind: "output",
          outputIndex: BigInt(outputIndex),
          assetIndex: outcome.assetIndex,
        },
      };
    if (outcome.kind === "counted") entryCount = outcome.entryCount;
  }
  let mintIndex = 0n;
  for (const item of material.fields[5]!) {
    const declared = tryMintDeclaredCount(item);
    if (declared === null) return { kind: "malformed" };
    if (entryCount + declared > MAX)
      return {
        kind: "crossing",
        crossing: {
          kind: "mint",
          mintIndex: mintIndex + MAX - entryCount,
        },
      };
    entryCount += declared;
    mintIndex += declared;
  }
  return { kind: "crossing", crossing: null };
};

/** The entry units of the bound transaction, in the producer's order;
 * `null` when a spent input has no descriptor in the event pre-state, or an
 * output or mint item is not in the shape the fold reads; either makes an
 * earlier phase the first fault. */
export const distinctAssetUnits = (
  material: DirectScriptMaterial,
): SDK.DistinctAssetUnits | null => {
  const inputs: { scheduleIndex: bigint; entries: bigint }[] = [];
  for (const [ordinal, item] of material.fields[0]!.entries()) {
    const descriptor = spentDescriptor(material, item);
    if (descriptor === undefined) return null;
    inputs.push({
      scheduleIndex: inputScheduleIndex(material, ordinal),
      entries: BigInt(
        decodeMidgardLedgerOutputCommitment(descriptor).assetCount,
      ),
    });
  }
  try {
    return {
      inputs,
      outputs: material.fields[2]!.map(outputPolicySizes),
      mint: material.fields[5]!.map(mintDeclaredCount),
    };
  } catch (error) {
    if (error instanceof UnreadableItem) return null;
    throw error;
  }
};
