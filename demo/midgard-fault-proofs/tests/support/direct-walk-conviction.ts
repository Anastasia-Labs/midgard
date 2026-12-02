/** Drives a convicting direct-walk thread from a fresh harness to its
 * terminal and checks the permanent fraud-proof token. */
import { outRefLabel } from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";
import { expect } from "vitest";

import type { DirectPurposeReplay } from "../../src/direct-purpose-family/artifact-family.js";
import type { DirectPurposeContracts } from "../../src/direct-purpose-family/family.js";
import type {
  DirectWalkFamily,
  DirectWalkProof,
} from "../../src/direct-purpose-family/walk-family.js";
import type { DirectScriptMaterial } from "../../src/direct-script-derivation/material.js";
import {
  type DirectWalkCategory,
  type DirectWalkHarness,
  type DirectWalkPlan,
  type DirectWalkScenario,
  driveDirectWalkThread,
  expectWithinBounds,
  makeDirectWalkHarness,
  publishDirectWalkRoles,
} from "./direct-walk-emulator.js";
import { expectSingleUtxoWithUnit } from "./emulator/emulator-context.js";

export const convictDirectWalk = async <
  Prepared extends DirectPurposeReplay,
  Proof extends DirectWalkProof,
  Plan extends Proof & DirectWalkPlan & { readonly convicts: boolean },
  Scenario extends DirectWalkScenario & {
    readonly setup: { readonly headerHash: string };
  },
>({
  walk,
  prepare,
  setup,
}: {
  readonly walk: DirectWalkFamily<DirectWalkCategory, number, Prepared, Proof>;
  readonly prepare: (args: {
    readonly material: DirectScriptMaterial;
    readonly contracts: DirectPurposeContracts;
    readonly prover: string;
  }) => Plan | Promise<Plan>;
  readonly setup: (harness: DirectWalkHarness) => Promise<Scenario>;
}) => {
  const harness = await makeDirectWalkHarness(walk);
  const scenario = await setup(harness);
  const references = await publishDirectWalkRoles(harness, walk);
  const run = await driveDirectWalkThread({
    walk,
    prepare,
    harness,
    scenario,
    references,
  });
  expect(run.prepared.convicts).toBe(true);
  const outcome = await run.terminal();
  expectWithinBounds(run.steps);
  expect(outcome.fraudulentHeaderHash).toBe(scenario.setup.headerHash);
  const token = await expectSingleUtxoWithUnit(
    harness.proverLucid,
    harness.direct.fraudProof.spendingScriptAddress,
    outcome.fraudProofUnit,
  );
  expect(outRefLabel(token)).toBe(outcome.fraudProofOutRef);
  expect(Data.from(token.datum!, SDK.FraudProofTokenDatum)).toStrictEqual({
    fraud_prover: harness.proverSigner.paymentKeyHash,
  });
  for (const step of harness.direct.steps)
    await expect(
      harness.proverLucid.utxosAtWithUnit(step.spendingScriptAddress, run.unit),
    ).resolves.toHaveLength(0);
  return { harness, scenario, run };
};
