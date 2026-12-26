import {
  encodeMintDeclaredGrammarCheckpoint,
  hashMintDeclaredGrammarCheckpoint,
  hashMintDeclaredWalkCheckpoint,
  type MintDeclaredAssetLimitStagedPlan,
  mintDeclaredGrammarTargetExtent,
  type MintDeclaredTargetExtent,
} from "./staged-plan.js";

export type MintDeclaredAssetLimitStep02Action =
  | { readonly kind: "direct" }
  | { readonly kind: "grammar_start" }
  | { readonly kind: "grammar_resume"; readonly nextOrdinal: number }
  | { readonly kind: "grammar_finish" }
  /**
   * Closes a rejection naming a policy field 5 lacks: a negative coordinate
   * at once, and one past the field's last item from the directly opened
   * field or, `fromGrammar`, from the certified walk.
   */
  | { readonly kind: "absent"; readonly fromGrammar: boolean };

/** The redeemer-level shape of one step-02 action, checkpoint bytes included. */
export type MintDeclaredAssetLimitStep02WireAction =
  | { readonly kind: "direct" }
  | { readonly kind: "grammar_start"; readonly itemBudget: bigint }
  | {
      readonly kind: "grammar_resume";
      readonly checkpointBytesHex: string;
      readonly itemBudget: bigint;
    }
  | { readonly kind: "grammar_finish"; readonly checkpointBytesHex: string }
  | { readonly kind: "absent"; readonly checkpointBytesHex: string };

export type MintDeclaredAssetLimitStep02Successor =
  | Readonly<{
      kind: "grammar";
      checkpointHash: string;
      targetExtent: MintDeclaredTargetExtent | null;
    }>
  | Readonly<{ kind: "fold"; checkpointHash: string }>
  | Readonly<{ kind: "absent" }>;

/** The wire action and successor the staged plan prescribes for `action`. */
export const mintDeclaredStep02WirePlan = ({
  staged,
  action,
  policyIndex,
}: {
  readonly staged: Pick<
    MintDeclaredAssetLimitStagedPlan,
    "grammar" | "initialWalk" | "items"
  > & {
    readonly target?: Pick<
      MintDeclaredAssetLimitStagedPlan["target"],
      "policyIndex"
    >;
  };
  readonly action: MintDeclaredAssetLimitStep02Action;
  readonly policyIndex?: bigint;
}): {
  readonly action: MintDeclaredAssetLimitStep02WireAction;
  readonly next: MintDeclaredAssetLimitStep02Successor;
} => {
  const itemBudget = 24n;
  const fold = {
    kind: "fold",
    checkpointHash: hashMintDeclaredWalkCheckpoint(staged.initialWalk),
  } as const;
  if (action.kind === "direct")
    return { action: { kind: "direct" }, next: fold };
  if (action.kind === "absent")
    return {
      action: {
        kind: "absent",
        checkpointBytesHex: action.fromGrammar
          ? encodeMintDeclaredGrammarCheckpoint(
              staged.grammar.at(-1)!,
            ).toString("hex")
          : "",
      },
      next: { kind: "absent" },
    };
  if (action.kind === "grammar_finish")
    return {
      action: {
        kind: "grammar_finish",
        checkpointBytesHex: encodeMintDeclaredGrammarCheckpoint(
          staged.grammar.at(-1)!,
        ).toString("hex"),
      },
      next: fold,
    };
  const checkpoint =
    action.kind === "grammar_start"
      ? staged.grammar[0]
      : staged.grammar[action.nextOrdinal];
  if (checkpoint === undefined)
    throw new Error("mintDeclaredAssetLimit: grammar ordinal is outside plan");
  const resolvedPolicyIndex =
    policyIndex ??
    (staged.target === undefined ? -1n : BigInt(staged.target.policyIndex));
  const next = {
    kind: "grammar",
    checkpointHash: hashMintDeclaredGrammarCheckpoint(checkpoint),
    targetExtent: mintDeclaredGrammarTargetExtent({
      items: staged.items,
      checkpoint,
      policyIndex: resolvedPolicyIndex,
    }),
  } as const;
  if (action.kind === "grammar_start")
    return { action: { kind: "grammar_start", itemBudget }, next };
  return {
    action: {
      kind: "grammar_resume",
      checkpointBytesHex: encodeMintDeclaredGrammarCheckpoint(
        staged.grammar[action.nextOrdinal - 1]!,
      ).toString("hex"),
      itemBudget,
    },
    next,
  };
};
