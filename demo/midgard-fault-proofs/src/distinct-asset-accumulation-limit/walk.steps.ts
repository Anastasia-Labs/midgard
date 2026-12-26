/** The planner's model of each `distinctAssetAccumulationLimit` fold step:
 * from a step's input state and its batch, the state the validator requires
 * it to write. */
import { decodeMidgardLedgerOutputCommitment } from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/fraud-proof";

import type { DirectScriptMaterial } from "../direct-script-derivation/material.js";
import { DISTINCT_ASSET_ACCUMULATION_LIMIT_CATEGORY_LABEL as LABEL } from "./contracts.js";
import {
  countOutput,
  inputScheduleIndex,
  type OutputResume,
  spentDescriptor,
  tryMintDeclaredCount,
  tryOutputValueStart,
} from "./fold.js";

const MAX = SDK.DISTINCT_ASSET_ACCUMULATION_LIMIT_MAX_ENTRIES;

/** A position in one field's fold: the item under the cursor, the entries
 * folded so far, a part-counted output's resume point and the flat index of
 * the next mint asset. */
export type FoldPosition = Readonly<{
  index: number;
  entryCount: bigint;
  resume: OutputResume | null;
  mintIndex: bigint;
}>;

export type FoldStep =
  | Readonly<{ kind: "walked"; position: FoldPosition }>
  | Readonly<{ kind: "crosses"; crossing: SDK.ValueFaultPosition }>
  | Readonly<{ kind: "malformed" }>;

export const START_FOLD_POSITION: FoldPosition = {
  index: 0,
  entryCount: 0n,
  resume: null,
  mintIndex: 0n,
};

/** Each spent input's descriptor asset count, in field order. */
export const spentEntries = (
  material: DirectScriptMaterial,
): readonly bigint[] =>
  material.fields[0]!.map((item) => {
    const descriptor = spentDescriptor(material, item);
    if (descriptor === undefined)
      throw new Error(`${LABEL}: spent descriptor absent`);
    return BigInt(decodeMidgardLedgerOutputCommitment(descriptor).assetCount);
  });

/** `resolve_inputs_v1` over the items `[start, start + size)`. A crossing
 * names the input by its field-0 ordinal; the rank step moves it to its
 * schedule position. */
export const resolveStep = (
  entries: readonly bigint[],
  from: FoldPosition,
  size: number,
):
  | Readonly<{ kind: "walked"; position: FoldPosition }>
  | Readonly<{ kind: "crosses"; ordinal: number; assetIndex: bigint }> => {
  let entryCount = from.entryCount;
  for (let ordinal = from.index; ordinal < from.index + size; ordinal += 1) {
    const unit = entries[ordinal]!;
    if (entryCount + unit > MAX)
      return { kind: "crosses", ordinal, assetIndex: MAX - entryCount };
    entryCount += unit;
  }
  return {
    kind: "walked",
    position: { ...from, index: from.index + size, entryCount },
  };
};

/** The input crossing at its schedule position. */
export const rankedCrossing = (
  material: DirectScriptMaterial,
  ordinal: number,
  assetIndex: bigint,
): SDK.ValueFaultPosition => ({
  kind: "input",
  inputIndex: inputScheduleIndex(material, ordinal),
  assetIndex,
});

/** `outputs_loop`: opening an output costs one unit, each counted policy
 * and each skipped asset one more; the step stops when the field is
 * exhausted or the budget is spent. */
export const outputsStep = (
  items: readonly Uint8Array[],
  from: FoldPosition,
  budget: bigint,
  options?: { readonly allowMalformed?: boolean },
): FoldStep => {
  if (budget <= 0n) throw new Error(`${LABEL}: an output step needs budget`);
  const allowMalformed = options?.allowMalformed === true;
  let { index, entryCount, resume } = from;
  let left = budget;
  for (;;) {
    const item = items[index];
    if (item === undefined)
      throw new Error(`${LABEL}: the output walk is already exhausted`);
    let outcome;
    if (resume === null) {
      const start = tryOutputValueStart(item);
      if (start === null) {
        if (allowMalformed) return { kind: "malformed" };
        throw new Error(`${LABEL}: output item prefix is not canonical`);
      }
      outcome = countOutput(item, start, entryCount, left - 1n);
    } else {
      outcome = countOutput(item, resume, entryCount, left);
    }
    if (outcome.kind === "malformed") {
      if (allowMalformed) return { kind: "malformed" };
      throw new Error(`${LABEL}: output value is not canonical`);
    }
    if (outcome.kind === "crosses")
      return {
        kind: "crosses",
        crossing: {
          kind: "output",
          outputIndex: BigInt(index),
          assetIndex: outcome.assetIndex,
        },
      };
    if (outcome.kind === "paused")
      return {
        kind: "walked",
        position: {
          ...from,
          index,
          entryCount: outcome.entryCount,
          resume: outcome.resume,
        },
      };
    index += 1;
    entryCount = outcome.entryCount;
    resume = null;
    left = outcome.budget;
    if (index === items.length || left === 0n)
      return {
        kind: "walked",
        position: { ...from, index, entryCount, resume },
      };
  }
};

/** Every state an output's count can pause at, one unit at a time from its
 * opening, in order. */
export const outputPauses = (
  item: Uint8Array,
  entryCount: bigint,
): readonly Readonly<{ entryCount: bigint; resume: OutputResume }>[] => {
  const start = tryOutputValueStart(item);
  if (start === null) return [];
  const pauses: { entryCount: bigint; resume: OutputResume }[] = [];
  let outcome = countOutput(item, start, entryCount, 0n);
  while (outcome.kind === "paused") {
    pauses.push({ entryCount: outcome.entryCount, resume: outcome.resume });
    outcome = countOutput(item, outcome.resume, outcome.entryCount, 1n);
  }
  return pauses;
};

/** `mint_loop`: the field's end is the derivation's end, checked before the
 * policy count. */
export const mintStep = (
  items: readonly Uint8Array[],
  from: FoldPosition,
  count: number,
  options?: { readonly allowMalformed?: boolean },
): FoldStep | Readonly<{ kind: "done" }> => {
  if (count <= 0) throw new Error(`${LABEL}: a mint step needs a policy`);
  const allowMalformed = options?.allowMalformed === true;
  let { index, entryCount, mintIndex } = from;
  for (let left = count; ; left -= 1) {
    if (index === items.length) return { kind: "done" };
    if (left === 0)
      return {
        kind: "walked",
        position: { ...from, index, entryCount, mintIndex },
      };
    const declared = tryMintDeclaredCount(items[index]!);
    if (declared === null) {
      if (allowMalformed) return { kind: "malformed" };
      throw new Error(`${LABEL}: mint item header is not canonical`);
    }
    if (entryCount + declared > MAX)
      return {
        kind: "crosses",
        crossing: { kind: "mint", mintIndex: mintIndex + MAX - entryCount },
      };
    entryCount += declared;
    mintIndex += declared;
    index += 1;
  }
};

/** Larger than any output's work: counts a whole output in one call. */
const WHOLE_OUTPUT = 1n << 62n;

/** The fold position at the start of every item of each field, up to the
 * first crossing or malformed item; a field the fold never reaches has none. */
export const itemStarts = (
  material: DirectScriptMaterial,
  entries: readonly bigint[],
): Readonly<Record<0 | 2 | 5, readonly FoldPosition[]>> => {
  const inputs: FoldPosition[] = [START_FOLD_POSITION];
  const outputs: FoldPosition[] = [];
  const mint: FoldPosition[] = [];
  const starts = { 0: inputs, 2: outputs, 5: mint };
  let position = START_FOLD_POSITION;
  for (let index = 0; index < entries.length; index += 1) {
    const step = resolveStep(entries, position, 1);
    if (step.kind === "crosses") return starts;
    position = step.position;
    inputs.push(position);
  }
  position = { ...position, index: 0 };
  outputs.push(position);
  for (const [index, item] of material.fields[2]!.entries()) {
    const start = tryOutputValueStart(item);
    if (start === null) return starts;
    const outcome = countOutput(item, start, position.entryCount, WHOLE_OUTPUT);
    if (outcome.kind !== "counted") return starts;
    position = {
      ...position,
      index: index + 1,
      entryCount: outcome.entryCount,
    };
    outputs.push(position);
  }
  position = { ...position, index: 0 };
  mint.push(position);
  for (let index = 0; index < material.fields[5]!.length; index += 1) {
    const step = mintStep(material.fields[5]!, position, 1, {
      allowMalformed: true,
    });
    if (step.kind !== "walked") return starts;
    position = step.position;
    mint.push(position);
  }
  return starts;
};
