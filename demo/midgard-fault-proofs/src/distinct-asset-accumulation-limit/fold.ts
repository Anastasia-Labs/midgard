/** Byte-level twin of the `distinctAssetAccumulationLimit` fold
 * (`distinct-asset-accumulation-limit/fold.ak`): the output count with its
 * resume points and each mint policy's declared asset count. */
import { decodeMidgardLedgerOutputCommitment } from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/fraud-proof";

import type { DirectScriptMaterial } from "../direct-script-derivation/material.js";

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

/** Larger than any output's work: counts a whole output in one call. */
export const WHOLE_OUTPUT = 1n << 62n;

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
  for (const [outputIndex, item] of material.fields[2]!.entries()) {
    const start = tryOutputValueStart(item);
    if (start === null) return { kind: "malformed" };
    const outcome = countOutput(item, start, entryCount, WHOLE_OUTPUT);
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
