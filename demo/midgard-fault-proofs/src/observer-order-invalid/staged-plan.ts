import { computeHash32, decodeMidgardFieldPreimage } from "@al-ft/midgard-core";
import { PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION } from "@al-ft/midgard-sdk/fraud-proof";

import {
  advanceFieldGrammarCheckpoint,
  encodeFieldSemanticCheckpoint,
  type FieldGrammarCheckpoint,
  type FieldSemanticCheckpoint,
  initialFieldGrammarCheckpoint,
} from "../staged-field-walk/grammar-checkpoint.js";
import {
  advanceFieldSemanticCheckpoint,
  initialFieldSemanticCheckpoint,
} from "../staged-field-walk/semantic-checkpoint.js";
import {
  OBSERVER_ORDER_INVALID_ITEM_BUDGET,
  scanObserverOrderInvalid,
} from "./family.js";

const WALK_DOMAIN = Buffer.from("MidgardFieldWalkCheckpointV1", "ascii");
type ObserverOrderGrammarCheckpoint = FieldGrammarCheckpoint & {
  readonly fieldIndex: 3;
};
export type ObserverOrderWalkCheckpoint = FieldSemanticCheckpoint & {
  readonly fieldIndex: 3;
};
const grammar3 = (
  value: FieldGrammarCheckpoint,
): ObserverOrderGrammarCheckpoint =>
  ({ ...value, fieldIndex: 3 }) as ObserverOrderGrammarCheckpoint;
const walk3 = (value: FieldSemanticCheckpoint): ObserverOrderWalkCheckpoint =>
  ({ ...value, fieldIndex: 3 }) as ObserverOrderWalkCheckpoint;
const grammar6 = (value: ObserverOrderGrammarCheckpoint) => ({
  ...value,
  fieldIndex: 6,
});
const walk6 = (value: ObserverOrderWalkCheckpoint) => ({
  ...value,
  fieldIndex: 6,
});

export const encodeObserverOrderWalkCheckpoint = (
  value: ObserverOrderWalkCheckpoint,
): Buffer => {
  const encoded = encodeFieldSemanticCheckpoint(walk6(value));
  encoded[36] = 3;
  return encoded;
};
export const hashObserverOrderWalkCheckpoint = (
  value: ObserverOrderWalkCheckpoint,
): string =>
  computeHash32(
    Buffer.concat([WALK_DOMAIN, encodeObserverOrderWalkCheckpoint(value)]),
  ).toString("hex");

export type ObserverOrderInvalidStagedPlan = Readonly<{
  items: readonly Buffer[];
  initialWalk: ObserverOrderWalkCheckpoint;
  walk: readonly ObserverOrderWalkCheckpoint[];
  violation: boolean;
  previousObserverHex: string;
  observerHex: string;
}>;

export const planObserverOrderInvalidStagedWalk = ({
  transactionId,
  fieldPreimageCbor,
  observerIndex,
  itemBudget = OBSERVER_ORDER_INVALID_ITEM_BUDGET,
  direction,
}: {
  readonly transactionId: string;
  readonly fieldPreimageCbor: string;
  readonly observerIndex: bigint;
  readonly itemBudget?: number;
  readonly direction?: bigint;
}): ObserverOrderInvalidStagedPlan => {
  if (!Number.isSafeInteger(itemBudget) || itemBudget <= 0 || itemBudget > 24)
    throw new Error("observerOrderInvalid item budget must be in 1..24");
  const items = decodeMidgardFieldPreimage(
    Buffer.from(fieldPreimageCbor, "hex"),
  ).map(Buffer.from);
  const initialGrammar = grammar3(
    initialFieldGrammarCheckpoint({
      txId: transactionId,
      items,
    }),
  );
  let grammarCursor = initialGrammar;
  do {
    grammarCursor = grammar3(
      advanceFieldGrammarCheckpoint({
        checkpoint: grammar6(grammarCursor),
        items,
        budget: itemBudget,
      }),
    );
  } while (grammarCursor.nextItemIndex < items.length);
  const initialWalk = walk3(
    initialFieldSemanticCheckpoint({
      grammar: grammar6(grammarCursor),
      items,
    }),
  );
  const isDirB = direction === PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION;
  // In Dir B, an out-of-range coordinate (`obsIdx < 0 || count <= obsIdx`)
  // exits step_03 in O(1) on the very first transaction; an earlier violation
  // at `k < obsIdx` exits cleanly on the batch hitting `k`.
  const walk: ObserverOrderWalkCheckpoint[] = [];
  if (isDirB && (observerIndex < 0n || observerIndex >= BigInt(items.length))) {
    walk.push(initialWalk);
  } else {
    let target =
      observerIndex + 1n < BigInt(items.length)
        ? Number(observerIndex + 1n)
        : items.length;
    if (isDirB && observerIndex > 0n && observerIndex < BigInt(items.length)) {
      const cited = Number(observerIndex);
      for (let index = 1; index < cited; index += 1) {
        if (Buffer.compare(items[index - 1]!, items[index]!) >= 0) {
          target = index + 1;
          break;
        }
      }
    }
    let walkCursor = initialWalk;
    while (walkCursor.nextItemIndex < target) {
      const remaining = target - walkCursor.nextItemIndex;
      walkCursor = walk3(
        advanceFieldSemanticCheckpoint({
          checkpoint: walk6(walkCursor),
          txId: transactionId,
          items,
          budget: Math.min(itemBudget, remaining),
        }),
      );
      walk.push(walkCursor);
    }
    if (walk.length === 0) walk.push(initialWalk);
  }
  return Object.freeze({
    items: Object.freeze(items),
    initialWalk,
    walk: Object.freeze(walk),
    ...scanObserverOrderInvalid(items, observerIndex, { direction }),
  });
};

export const observerOrderPrefix = ({
  items,
  nextItemIndex,
  observerIndex,
}: {
  readonly items: readonly Uint8Array[];
  readonly nextItemIndex: number;
  readonly observerIndex: bigint;
}): Readonly<{ seen: number; previousObserver: string }> => {
  // A negative ordinal names no item: its walk never leaves the start.
  if (
    !Number.isSafeInteger(nextItemIndex) ||
    nextItemIndex < 0 ||
    BigInt(nextItemIndex) > (observerIndex > 0n ? observerIndex : 0n)
  )
    throw new Error("observerOrderInvalid prefix cursor is invalid");
  let previousObserver = "";
  for (let index = 0; index < nextItemIndex; index += 1) {
    const item = Buffer.from(items[index] ?? []);
    if (item.length !== 28)
      throw new Error("observerOrderInvalid prefix item width changed");
    if (
      index > 0 &&
      Buffer.compare(Buffer.from(previousObserver, "hex"), item) >= 0
    )
      throw new Error("observerOrderInvalid prefix crossed before target");
    previousObserver = item.toString("hex");
  }
  return Object.freeze({ seen: nextItemIndex, previousObserver });
};
