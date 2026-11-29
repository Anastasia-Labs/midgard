/** The `missingRedeemer` family's emulator driver: the walk-keyed driver
 * with the purpose to observe. */
import type * as SDK from "@al-ft/midgard-sdk/fraud-proof";
import { expect } from "vitest";

import type { DirectPurposeRole } from "../../src/direct-purpose-family/index.js";
import {
  MISSING_REDEEMER_DIRECT_WALK,
  type MissingRedeemerProofPlan,
  prepareMissingRedeemerProof,
} from "../../src/missing-redeemer/index.js";
import {
  type DirectWalkHarness,
  driveDirectWalkThread,
  expectWithinBounds,
  publishDirectWalkRoles,
  type RoleReference,
  stepTable,
} from "./direct-walk-emulator.js";
import { expectSingleUtxoWithUnit } from "./emulator/emulator-context.js";
import type { MissingRedeemerScenario } from "./missing-redeemer-emulator.subject.js";

/** Genuine Init, the source-appropriate step-01, and the planned custody up
 * to the terminal's input. Every thread transaction is measured. */
export const driveMissingRedeemerThread = ({
  harness,
  scenario,
  references,
  observed,
  transitions,
}: {
  readonly harness: DirectWalkHarness;
  readonly scenario: MissingRedeemerScenario;
  readonly references: ReadonlyMap<DirectPurposeRole, RoleReference>;
  readonly observed?: SDK.DirectPurposeCoordinate;
  /** Replaces the planned custody (e.g. a prefix for refusal rows). */
  readonly transitions?: (
    prepared: MissingRedeemerProofPlan,
  ) => MissingRedeemerProofPlan["transitions"];
}) =>
  driveDirectWalkThread({
    harness,
    walk: MISSING_REDEEMER_DIRECT_WALK,
    scenario,
    references,
    prepare: (args) =>
      prepareMissingRedeemerProof({
        ...args,
        ...(observed === undefined ? {} : { observed }),
      }),
    ...(transitions === undefined ? {} : { transitions }),
  });

/** Drives a convicting thread to its terminal and checks the token. */
export const convictAndCheck = async (
  harness: DirectWalkHarness,
  scenario: MissingRedeemerScenario,
  label: string,
) => {
  const references = await publishDirectWalkRoles(
    harness,
    MISSING_REDEEMER_DIRECT_WALK,
  );
  const run = await driveMissingRedeemerThread({
    harness,
    scenario,
    references,
  });
  expect(run.prepared.convicts).toBe(true);
  const outcome = await run.terminal();
  console.log(`MR ${label} steps`, JSON.stringify(stepTable(run.steps)));
  expectWithinBounds(run.steps);
  expect(outcome.fraudulentHeaderHash).toBe(scenario.setup.headerHash);
  await expectSingleUtxoWithUnit(
    harness.proverLucid,
    harness.direct.fraudProof.spendingScriptAddress,
    outcome.fraudProofUnit,
  );
  return run;
};
