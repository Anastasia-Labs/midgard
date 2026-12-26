import { encodeCbor } from "@al-ft/midgard-core";
import { hashHexWithBlake2b } from "@al-ft/midgard-sdk/core";
import {
  encodeVerdictSubject,
  PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION,
  PROOF_THREAD_SOURCE_KIND_FORCED,
  type VerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Effect } from "effect";

import { cborDefiniteBytes } from "../cbor-serialise.js";

const DOMAIN = Buffer.from(
  "midgard/fraud-proofs/input-set-uniqueness/checkpoint-v1",
  "utf8",
);

export const INPUT_SET_UNIQUENESS_SCAN_BATCH = 32;

export type BoundDuplicateInput = Readonly<{
  subject: VerdictSubject;
  first_field_index: bigint;
  first_item_index: bigint;
  second_field_index: bigint;
  second_item_index: bigint;
}>;

export type InputSetUniqueScanState = Readonly<{
  bound: BoundDuplicateInput;
  spend_count: bigint;
  reference_count: bigint;
  spend_cursor: bigint;
  reference_cursor: bigint;
  previous_item: string;
  next_expected_script_hash: string;
  checkpoint_hash: string;
}>;

const canonicalItem = (value: string, label: string): string => {
  if (!/^825820[0-9a-f]{64}19[0-9a-f]{4}$/u.test(value)) {
    throw new Error(`${label} is not a canonical 38-byte out-ref item`);
  }
  return value;
};

export const bindForcedDuplicateInput = (
  subject: VerdictSubject,
): BoundDuplicateInput => {
  if (
    subject.direction !== PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION ||
    subject.source_kind !== PROOF_THREAD_SOURCE_KIND_FORCED ||
    subject.rejection_reason === null ||
    typeof subject.rejection_reason !== "object" ||
    !("DuplicateInput" in subject.rejection_reason)
  ) {
    throw new Error(
      "input-set-uniqueness forced subject does not carry DuplicateInput",
    );
  }
  return Object.freeze({ subject, ...subject.rejection_reason.DuplicateInput });
};

const coordinateIsInRange = (
  field: bigint,
  item: bigint,
  spendCount: bigint,
  referenceCount: bigint,
): boolean =>
  item >= 0n &&
  (field === 0n
    ? item < spendCount
    : field === 1n
      ? item < referenceCount
      : false);

/** True when the accused pair cannot name two distinct inputs: either
 * coordinate lies outside the spend or reference field it names (or names
 * another field), or both name the same input. Such a pair names no
 * duplicate, so the rejection is contradicted without scanning the union. */
export const inputSetPairNamesNoDuplicate = ({
  bound,
  spendCount,
  referenceCount,
}: {
  readonly bound: BoundDuplicateInput;
  readonly spendCount: bigint;
  readonly referenceCount: bigint;
}): boolean =>
  !coordinateIsInRange(
    bound.first_field_index,
    bound.first_item_index,
    spendCount,
    referenceCount,
  ) ||
  !coordinateIsInRange(
    bound.second_field_index,
    bound.second_item_index,
    spendCount,
    referenceCount,
  ) ||
  (bound.first_field_index === bound.second_field_index &&
    bound.first_item_index === bound.second_item_index);

const listIsStrictlyIncreasing = (
  items: readonly string[],
  label: string,
): readonly string[] | null => {
  const validated = items.map((item, index) =>
    canonicalItem(item, `${label} item ${index}`),
  );
  for (let index = 1; index < validated.length; index += 1) {
    if ((validated[index - 1] as string) >= (validated[index] as string)) {
      return null;
    }
  }
  return validated;
};

/** True when both spend and reference input lists are individually strictly
 * ascending canonical 38-byte out-ref items AND disjoint (`spend ∩ ref = ∅`),
 * allowing interleaved order (`min(ref) < max(spend)`). */
export const inputSetsAreStrictlyIncreasingAndDisjoint = ({
  spendInputItemCbors,
  referenceInputItemCbors,
}: {
  readonly spendInputItemCbors: readonly string[];
  readonly referenceInputItemCbors: readonly string[];
}): boolean => {
  const spends = listIsStrictlyIncreasing(
    spendInputItemCbors,
    "input-set spend",
  );
  const references = listIsStrictlyIncreasing(
    referenceInputItemCbors,
    "input-set reference",
  );
  if (spends === null || references === null) return false;
  const seenSpends = new Set(spends);
  return references.every((item) => !seenSpends.has(item));
};

export type InputSetUniqueScanStep = Readonly<{
  spendCursor: bigint;
  referenceCursor: bigint;
  previousItem: string;
  advancedCount: number;
}>;

/** Bounded two-pointer ascending merge matching Plutarch
 * `input_set_uniqueness/step_04` `Advance` (up to `INPUT_SET_UNIQUENESS_SCAN_BATCH`
 * steps per hop, stopping when one batch runs out while the other side still
 * has remaining items). */
export const advanceInputSetUniqueScan = ({
  spendInputItemCbors,
  referenceInputItemCbors,
  spendCursor,
  referenceCursor,
  previousItem,
}: {
  readonly spendInputItemCbors: readonly string[];
  readonly referenceInputItemCbors: readonly string[];
  readonly spendCursor: bigint;
  readonly referenceCursor: bigint;
  readonly previousItem: string;
}): InputSetUniqueScanStep => {
  const spendCount = BigInt(spendInputItemCbors.length);
  const referenceCount = BigInt(referenceInputItemCbors.length);
  if (
    spendCursor < 0n ||
    spendCursor > spendCount ||
    referenceCursor < 0n ||
    referenceCursor > referenceCount
  ) {
    throw new Error("input-set-uniqueness: cursor out of range");
  }
  const spendRem = Math.min(
    INPUT_SET_UNIQUENESS_SCAN_BATCH,
    Number(spendCount - spendCursor),
  );
  const refRem = Math.min(
    INPUT_SET_UNIQUENESS_SCAN_BATCH,
    Number(referenceCount - referenceCursor),
  );
  const spendStart = Number(spendCursor);
  const refStart = Number(referenceCursor);
  let si = 0;
  let ri = 0;
  let isFirst = spendCursor + referenceCursor === 0n;
  let prev = previousItem;
  if (!isFirst) canonicalItem(prev, "previous item");
  for (
    let stepsLeft = INPUT_SET_UNIQUENESS_SCAN_BATCH;
    stepsLeft > 0;
    stepsLeft -= 1
  ) {
    if (si < spendRem && ri < refRem) {
      const s = canonicalItem(
        spendInputItemCbors[spendStart + si]!,
        `spend input ${(spendStart + si).toString()}`,
      );
      const r = canonicalItem(
        referenceInputItemCbors[refStart + ri]!,
        `reference input ${(refStart + ri).toString()}`,
      );
      if (s === r) {
        throw new Error(
          "input-set-uniqueness: spend and reference inputs overlap",
        );
      }
      if (s < r) {
        if (!isFirst && prev >= s) {
          throw new Error(
            "input-set-uniqueness: spend inputs are not strictly increasing",
          );
        }
        prev = s;
        si += 1;
        isFirst = false;
      } else {
        if (!isFirst && prev >= r) {
          throw new Error(
            "input-set-uniqueness: reference inputs are not strictly increasing",
          );
        }
        prev = r;
        ri += 1;
        isFirst = false;
      }
    } else if (
      si < spendRem &&
      referenceCursor + BigInt(ri) === referenceCount
    ) {
      const s = canonicalItem(
        spendInputItemCbors[spendStart + si]!,
        `spend input ${(spendStart + si).toString()}`,
      );
      if (!isFirst && prev >= s) {
        throw new Error(
          "input-set-uniqueness: spend inputs are not strictly increasing",
        );
      }
      prev = s;
      si += 1;
      isFirst = false;
    } else if (ri < refRem && spendCursor + BigInt(si) === spendCount) {
      const r = canonicalItem(
        referenceInputItemCbors[refStart + ri]!,
        `reference input ${(refStart + ri).toString()}`,
      );
      if (!isFirst && prev >= r) {
        throw new Error(
          "input-set-uniqueness: reference inputs are not strictly increasing",
        );
      }
      prev = r;
      ri += 1;
      isFirst = false;
    } else {
      break;
    }
  }
  const advancedCount = si + ri;
  if (advancedCount === 0) {
    throw new Error("input-set-uniqueness: scan is complete");
  }
  return Object.freeze({
    spendCursor: spendCursor + BigInt(si),
    referenceCursor: referenceCursor + BigInt(ri),
    previousItem: prev,
    advancedCount,
  });
};

export const inputSetUniquenessCheckpoint = ({
  bound,
  spendCount,
  referenceCount,
  spendCursor,
  referenceCursor,
  previousItem,
  nextExpectedScriptHash,
}: {
  readonly bound: BoundDuplicateInput;
  readonly spendCount: bigint;
  readonly referenceCount: bigint;
  readonly spendCursor: bigint;
  readonly referenceCursor: bigint;
  readonly previousItem: string;
  readonly nextExpectedScriptHash: string;
}): string => {
  if (!/^[0-9a-f]{56}$/u.test(nextExpectedScriptHash)) {
    throw new Error("next expected script hash must be 28-byte lowercase hex");
  }
  if (previousItem !== "") canonicalItem(previousItem, "previous item");
  const integers = [
    bound.first_field_index,
    bound.first_item_index,
    bound.second_field_index,
    bound.second_item_index,
    spendCount,
    referenceCount,
    spendCursor,
    referenceCursor,
  ].map((value) => Buffer.from(encodeCbor(value)));
  const material = Buffer.concat([
    DOMAIN,
    encodeVerdictSubject(bound.subject),
    ...integers,
    cborDefiniteBytes(Buffer.from(previousItem, "hex")),
    cborDefiniteBytes(Buffer.from(nextExpectedScriptHash, "hex")),
  ]).toString("hex");
  return Effect.runSync(hashHexWithBlake2b(material, 32));
};

/**
 * True when both accused coordinates name valid in-range positions in fields
 * 0/1 whose canonical 38-byte out-ref items are byte-unequal. Mirrors
 * Plutarch `input_set_uniqueness/step_04` Arm 2 (`ItemDistinct`), which
 * convicts in O(1) without scanning the input union.
 */
export const inputSetPairItemsAreDistinct = ({
  bound,
  spendInputItemCbors,
  referenceInputItemCbors,
}: {
  readonly bound: BoundDuplicateInput;
  readonly spendInputItemCbors: readonly string[];
  readonly referenceInputItemCbors: readonly string[];
}): boolean => {
  const itemAt = (field: bigint, index: bigint): string | null => {
    if (index < 0n) return null;
    const list =
      field === 0n
        ? spendInputItemCbors
        : field === 1n
          ? referenceInputItemCbors
          : null;
    if (list === null || index >= BigInt(list.length)) return null;
    return canonicalItem(
      list[Number(index)]!,
      `input-set field ${field.toString()} item ${index.toString()}`,
    );
  };
  const first = itemAt(bound.first_field_index, bound.first_item_index);
  const second = itemAt(bound.second_field_index, bound.second_item_index);
  return first !== null && second !== null && first !== second;
};

export type InputSetUniquenessStep04Route =
  | "finalize"
  | "itemDistinct"
  | "advance";

/**
 * Picks the shortest valid `input_set_uniqueness/step_04` arm for a live scan
 * state: Arm 1 (`Finalize`) when the accused pair names no duplicate or the
 * scan has already finished, Arm 2 (`ItemDistinct`) for an O(1) proof whenever
 * the accused in-range pair holds distinct out-refs, otherwise Arm 0
 * (`Advance`).
 */
export const selectInputSetUniquenessStep04Route = ({
  state,
  spendInputItemCbors,
  referenceInputItemCbors,
}: {
  readonly state: InputSetUniqueScanState;
  readonly spendInputItemCbors: readonly string[];
  readonly referenceInputItemCbors: readonly string[];
}): InputSetUniquenessStep04Route => {
  if (
    (state.spend_cursor === state.spend_count &&
      state.reference_cursor === state.reference_count) ||
    inputSetPairNamesNoDuplicate({
      bound: state.bound,
      spendCount: state.spend_count,
      referenceCount: state.reference_count,
    })
  ) {
    return "finalize";
  }
  if (
    inputSetPairItemsAreDistinct({
      bound: state.bound,
      spendInputItemCbors,
      referenceInputItemCbors,
    })
  ) {
    return "itemDistinct";
  }
  return "advance";
};

export const requireAuthenticInputSetUniqueScanState = (
  state: InputSetUniqueScanState,
): void => {
  const expected = inputSetUniquenessCheckpoint({
    bound: state.bound,
    spendCount: state.spend_count,
    referenceCount: state.reference_count,
    spendCursor: state.spend_cursor,
    referenceCursor: state.reference_cursor,
    previousItem: state.previous_item,
    nextExpectedScriptHash: state.next_expected_script_hash,
  });
  if (expected !== state.checkpoint_hash) {
    throw new Error("input-set-uniqueness: checkpoint changed");
  }
};
