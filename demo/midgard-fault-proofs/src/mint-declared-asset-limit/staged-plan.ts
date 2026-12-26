import {
  computeHash32,
  decodeMidgardFieldPreimage,
  encodeMidgardDefiniteBytes,
} from "@al-ft/midgard-core";

import {
  advanceFieldGrammarCheckpoint,
  encodeFieldGrammarCheckpoint,
  encodeFieldSemanticCheckpoint,
  type FieldGrammarCheckpoint,
  type FieldSemanticCheckpoint,
  initialFieldGrammarCheckpoint,
  offsetAt,
} from "../staged-field-walk/grammar-checkpoint.js";
import {
  advanceFieldSemanticCheckpoint,
  initialFieldSemanticCheckpoint,
} from "../staged-field-walk/semantic-checkpoint.js";
import {
  advanceMintDeclaredFold,
  type MintDeclaredAssetLimitTargetExtentData,
} from "./family.advance-mint-declared-fold.js";
import {
  decodeMintDeclaredPolicyHeader,
  initialMintDeclaredFoldCursor,
  MINT_DECLARED_ASSET_LIMIT_FOLD_BUDGET,
  MINT_DECLARED_ASSET_LIMIT_POLICY_BUDGET,
  MINT_DECLARED_OUTCOME_CROSSING,
  MINT_DECLARED_OUTCOME_SCANNING,
  type MintDeclaredFoldCursor,
  type MintDeclaredFoldTarget,
} from "./family.begin-mint-declared-policy.js";

const GRAMMAR_DOMAIN = Buffer.from("MidgardFieldGrammarCheckpointV1", "ascii");
const WALK_DOMAIN = Buffer.from("MidgardFieldWalkCheckpointV1", "ascii");

export type MintDeclaredGrammarCheckpoint = FieldGrammarCheckpoint & {
  readonly fieldIndex: 5;
};
export type MintDeclaredWalkCheckpoint = FieldSemanticCheckpoint & {
  readonly fieldIndex: 5;
};

const grammar5 = (
  value: FieldGrammarCheckpoint,
): MintDeclaredGrammarCheckpoint =>
  ({ ...value, fieldIndex: 5 }) as MintDeclaredGrammarCheckpoint;
const walk5 = (value: FieldSemanticCheckpoint): MintDeclaredWalkCheckpoint =>
  ({ ...value, fieldIndex: 5 }) as MintDeclaredWalkCheckpoint;
const grammar6 = (value: MintDeclaredGrammarCheckpoint) => ({
  ...value,
  fieldIndex: 6,
});
const walk6 = (value: MintDeclaredWalkCheckpoint) => ({
  ...value,
  fieldIndex: 6,
});

export const encodeMintDeclaredGrammarCheckpoint = (
  value: MintDeclaredGrammarCheckpoint,
): Buffer => {
  const encoded = encodeFieldGrammarCheckpoint(grammar6(value));
  encoded[36] = 5;
  return encoded;
};

export const encodeMintDeclaredWalkCheckpoint = (
  value: MintDeclaredWalkCheckpoint,
): Buffer => {
  const encoded = encodeFieldSemanticCheckpoint(walk6(value));
  encoded[36] = 5;
  return encoded;
};

export const hashMintDeclaredGrammarCheckpoint = (
  value: MintDeclaredGrammarCheckpoint,
): string =>
  computeHash32(
    Buffer.concat([GRAMMAR_DOMAIN, encodeMintDeclaredGrammarCheckpoint(value)]),
  ).toString("hex");

export const hashMintDeclaredWalkCheckpoint = (
  value: MintDeclaredWalkCheckpoint,
): string =>
  computeHash32(
    Buffer.concat([WALK_DOMAIN, encodeMintDeclaredWalkCheckpoint(value)]),
  ).toString("hex");

/** Captured `(payloadOffset, payloadLength)` byte range of the target mint item. */
export type MintDeclaredTargetExtent = Readonly<{
  payloadOffset: bigint;
  payloadLength: bigint;
}>;

/** Payload byte extent of `items[policyIndex]` inside the encoded field-5 preimage. */
export const mintDeclaredItemPayloadExtent = ({
  items,
  policyIndex,
}: {
  readonly items: readonly Uint8Array[];
  readonly policyIndex: number;
}): MintDeclaredTargetExtent => {
  const item = items[policyIndex];
  if (item === undefined)
    throw new Error(
      "mintDeclaredAssetLimit policy coordinate is outside field 5",
    );
  const itemStart = offsetAt(items, policyIndex);
  const wrapLength = encodeMidgardDefiniteBytes(item).length - item.length;
  return Object.freeze({
    payloadOffset: BigInt(itemStart + wrapLength),
    payloadLength: BigInt(item.length),
  });
};

/**
 * `Grammar.target_extent` committed after `checkpoint`: `null` before the
 * target policy index is reached (or when absent), and the item's payload
 * extent once `0 <= policyIndex < checkpoint.nextItemIndex`.
 */
export const mintDeclaredGrammarTargetExtent = ({
  items,
  checkpoint,
  policyIndex,
}: {
  readonly items: readonly Uint8Array[];
  readonly checkpoint: Pick<MintDeclaredGrammarCheckpoint, "nextItemIndex">;
  readonly policyIndex: bigint;
}): MintDeclaredTargetExtent | null => {
  if (policyIndex < 0n || BigInt(checkpoint.nextItemIndex) <= policyIndex)
    return null;
  return mintDeclaredItemPayloadExtent({
    items,
    policyIndex: Number(policyIndex),
  });
};

export const mintDeclaredTargetExtentData = (
  extent: MintDeclaredTargetExtent | null,
): MintDeclaredAssetLimitTargetExtentData | null =>
  extent === null
    ? null
    : {
        payload_offset: extent.payloadOffset,
        payload_length: extent.payloadLength,
      };

/** The fold cursor and walk position committed after one step-03 transaction. */
export type MintDeclaredFoldSnapshot = Readonly<{
  cursor: MintDeclaredFoldCursor;
  checkpoint: MintDeclaredWalkCheckpoint;
}>;

export type MintDeclaredAssetLimitStagedPlan = Readonly<{
  items: readonly Buffer[];
  initialGrammar: MintDeclaredGrammarCheckpoint;
  initialWalk: MintDeclaredWalkCheckpoint;
  grammar: readonly MintDeclaredGrammarCheckpoint[];
  /** One entry per step-03 transaction; the last one carries the decision. */
  walk: readonly MintDeclaredFoldSnapshot[];
  foldBudget: number;
  target: MintDeclaredFoldTarget;
  crossing: boolean;
  targetPolicyId: string;
  targetDeclaredCount: number;
  accumulatedCount: number;
}>;

export const initialMintDeclaredFoldSnapshot = (
  plan: Pick<MintDeclaredAssetLimitStagedPlan, "initialWalk">,
): MintDeclaredFoldSnapshot =>
  Object.freeze({
    cursor: initialMintDeclaredFoldCursor(),
    checkpoint: plan.initialWalk,
  });

/** One step-03 transaction of `budget` units from `snapshot`. */
export const advanceMintDeclaredFoldSnapshot = ({
  snapshot,
  transactionId,
  items,
  target,
  budget,
}: {
  readonly snapshot: MintDeclaredFoldSnapshot;
  readonly transactionId: string;
  readonly items: readonly Uint8Array[];
  readonly target: MintDeclaredFoldTarget;
  readonly budget: number;
}): MintDeclaredFoldSnapshot => {
  const advanced = advanceMintDeclaredFold({
    cursor: snapshot.cursor,
    nextItemIndex: snapshot.checkpoint.nextItemIndex,
    items,
    target,
    budget,
  });
  const closed = advanced.nextItemIndex - snapshot.checkpoint.nextItemIndex;
  const checkpoint =
    closed === 0
      ? snapshot.checkpoint
      : walk5(
          advanceFieldSemanticCheckpoint({
            checkpoint: walk6(snapshot.checkpoint),
            txId: transactionId,
            items,
            budget: closed,
          }),
        );
  return Object.freeze({ cursor: advanced.cursor, checkpoint });
};

export type MintDeclaredAssetLimitFieldPlan = Pick<
  MintDeclaredAssetLimitStagedPlan,
  "items" | "initialGrammar" | "initialWalk" | "grammar" | "target"
>;

export type MintDeclaredAssetLimitGrammarPlan = Pick<
  MintDeclaredAssetLimitStagedPlan,
  "items" | "initialGrammar" | "initialWalk" | "grammar"
>;

/** The grammar certification and initial walk position of field 5. */
const planMintDeclaredGrammar = ({
  transactionId,
  items,
  itemBudget,
}: {
  readonly transactionId: string;
  readonly items: readonly Buffer[];
  readonly itemBudget: number;
}): MintDeclaredAssetLimitGrammarPlan => {
  if (!Number.isSafeInteger(itemBudget) || itemBudget <= 0 || itemBudget > 24)
    throw new Error("mintDeclaredAssetLimit item budget must be in 1..24");
  const initialGrammar = grammar5(
    initialFieldGrammarCheckpoint({
      txId: transactionId,
      items,
    }),
  );
  const grammar: MintDeclaredGrammarCheckpoint[] = [];
  let grammarCursor = initialGrammar;
  do {
    grammarCursor = grammar5(
      advanceFieldGrammarCheckpoint({
        checkpoint: grammar6(grammarCursor),
        items,
        budget: itemBudget,
      }),
    );
    grammar.push(grammarCursor);
  } while (grammarCursor.nextItemIndex < items.length);
  const initialWalk = walk5(
    initialFieldSemanticCheckpoint({
      grammar: grammar6(grammarCursor),
      items,
    }),
  );
  return Object.freeze({
    items: Object.freeze(items),
    initialGrammar,
    initialWalk,
    grammar: Object.freeze(grammar),
  });
};

/**
 * The grammar certification and initial walk position of field 5 plus the
 * bound target header, without folding: the part of a plan that exists for
 * any authenticated field, foldable to completion or not.
 */
export const planMintDeclaredAssetLimitField = ({
  transactionId,
  fieldPreimageCbor,
  policyIndex,
  itemBudget = MINT_DECLARED_ASSET_LIMIT_POLICY_BUDGET,
}: {
  readonly transactionId: string;
  readonly fieldPreimageCbor: string;
  readonly policyIndex: number;
  readonly itemBudget?: number;
}): MintDeclaredAssetLimitFieldPlan => {
  const items = decodeMidgardFieldPreimage(
    Buffer.from(fieldPreimageCbor, "hex"),
  ).map(Buffer.from);
  const targetItem = items[policyIndex];
  if (targetItem === undefined)
    throw new Error(
      "mintDeclaredAssetLimit policy coordinate is outside field 5",
    );
  const header = decodeMintDeclaredPolicyHeader(targetItem);
  const target: MintDeclaredFoldTarget = Object.freeze({
    policyIndex,
    targetPolicyId: header.policyId.toString("hex"),
    targetDeclaredCount: header.declaredCount,
  });
  return Object.freeze({
    ...planMintDeclaredGrammar({ transactionId, items, itemBudget }),
    target,
  });
};

/**
 * The grammar certification of field 5 for a rejection naming a policy the
 * field lacks: the count step 02 compares a coordinate past its last item
 * against. A negative coordinate closes without it.
 */
export const planMintDeclaredAbsentPolicy = ({
  transactionId,
  fieldPreimageCbor,
  policyIndex,
  itemBudget = MINT_DECLARED_ASSET_LIMIT_POLICY_BUDGET,
}: {
  readonly transactionId: string;
  readonly fieldPreimageCbor: string;
  readonly policyIndex: bigint;
  readonly itemBudget?: number;
}): MintDeclaredAssetLimitGrammarPlan => {
  const items = decodeMidgardFieldPreimage(
    Buffer.from(fieldPreimageCbor, "hex"),
  ).map(Buffer.from);
  if (policyIndex >= 0n && policyIndex < BigInt(items.length))
    throw new Error("mintDeclaredAssetLimit policy coordinate is in field 5");
  return planMintDeclaredGrammar({ transactionId, items, itemBudget });
};

export const planMintDeclaredAssetLimitStagedWalk = ({
  transactionId,
  fieldPreimageCbor,
  policyIndex,
  itemBudget = MINT_DECLARED_ASSET_LIMIT_POLICY_BUDGET,
  foldBudget = MINT_DECLARED_ASSET_LIMIT_FOLD_BUDGET,
}: {
  readonly transactionId: string;
  readonly fieldPreimageCbor: string;
  readonly policyIndex: number;
  readonly itemBudget?: number;
  readonly foldBudget?: number;
}): MintDeclaredAssetLimitStagedPlan => {
  if (
    !Number.isSafeInteger(foldBudget) ||
    foldBudget <= 0 ||
    foldBudget > MINT_DECLARED_ASSET_LIMIT_FOLD_BUDGET
  )
    throw new Error(
      `mintDeclaredAssetLimit fold budget must be in 1..${MINT_DECLARED_ASSET_LIMIT_FOLD_BUDGET.toString()}`,
    );
  const field = planMintDeclaredAssetLimitField({
    transactionId,
    fieldPreimageCbor,
    policyIndex,
    itemBudget,
  });
  const { items, initialWalk, target } = field;
  const walk: MintDeclaredFoldSnapshot[] = [];
  let snapshot = initialMintDeclaredFoldSnapshot({ initialWalk });
  while (snapshot.cursor.outcome === MINT_DECLARED_OUTCOME_SCANNING) {
    snapshot = advanceMintDeclaredFoldSnapshot({
      snapshot,
      transactionId,
      items,
      target,
      budget: foldBudget,
    });
    walk.push(snapshot);
  }
  return Object.freeze({
    ...field,
    walk: Object.freeze(walk),
    foldBudget,
    crossing: snapshot.cursor.outcome === MINT_DECLARED_OUTCOME_CROSSING,
    targetPolicyId: target.targetPolicyId,
    targetDeclaredCount: target.targetDeclaredCount,
    accumulatedCount: snapshot.cursor.accumulatedCount,
  });
};
