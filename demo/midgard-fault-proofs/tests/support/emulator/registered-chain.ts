import {
  type FraudProofCatalogueCategoryDeploymentInfo,
  type SpendingValidator as SdkSpendingValidator,
} from "@al-ft/midgard-sdk/core";
import { type Script } from "@lucid-evolution/lucid";
import { expect } from "vitest";

/**
 * The step shape every family-local `contracts.ts` declares: the script,
 * hash and address of the registered SDK spending validator.
 */
export type RegisteredFamilyStep = Readonly<{
  spendingScript: Script;
  spendingScriptHash: string;
  spendingScriptAddress: string;
}>;

type RegisteredStep = Pick<
  SdkSpendingValidator,
  "spendingScript" | "spendingScriptHash" | "spendingScriptAddress"
>;

/** Family-shaped steps taken from the registered chain, in blueprint order. */
export const familyStepsFromRegisteredChain = <
  const Steps extends readonly RegisteredStep[],
>(
  steps: Steps,
  titles: readonly string[],
): { readonly [Index in keyof Steps]: RegisteredFamilyStep } => {
  if (titles.length !== steps.length)
    throw new Error(
      `registered chain has ${steps.length.toString()} steps but ${titles.length.toString()} blueprint titles were declared`,
    );
  return steps.map((step) =>
    Object.freeze({
      spendingScript: step.spendingScript,
      spendingScriptHash: step.spendingScriptHash,
      spendingScriptAddress: step.spendingScriptAddress,
    }),
  ) as unknown as { readonly [Index in keyof Steps]: RegisteredFamilyStep };
};

/**
 * The family-side application and the registered SDK chain are two paths to
 * one deployed identity. A lifecycle suite asserts they agree step for step
 * before driving the registered chain, and that the catalogue category the
 * harness folded names that chain's first step.
 */
export const expectRegisteredChainParity = ({
  registered,
  applied,
  category,
}: {
  readonly registered: {
    readonly firstStep: RegisteredStep;
    readonly steps: readonly RegisteredStep[];
  };
  readonly applied: readonly { readonly spendingScriptHash: string }[];
  readonly category: Pick<
    FraudProofCatalogueCategoryDeploymentInfo,
    "scriptHash"
  >;
}): void => {
  expect(applied.map((step) => step.spendingScriptHash)).toStrictEqual(
    registered.steps.map((step) => step.spendingScriptHash),
  );
  expect(registered.firstStep.spendingScriptHash).toBe(
    registered.steps[0]?.spendingScriptHash,
  );
  expect(category.scriptHash).toBe(registered.firstStep.spendingScriptHash);
};
