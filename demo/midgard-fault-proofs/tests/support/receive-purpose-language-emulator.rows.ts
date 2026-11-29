/** Shared row drivers for the `receivePurposeLanguage` genuine-Init emulator
 * suites: bounds, conviction to a fraud-proof token, the terminal's refusal
 * of an honest leaf, and removal of the convicted block. */
import type * as SDK from "@al-ft/midgard-sdk/fraud-proof";
import { expect } from "vitest";

import { RECEIVE_PURPOSE_LANGUAGE_DIRECT_WALK } from "../../src/receive-purpose-language/index.js";
import {
  type DirectWalkHarness,
  expectWithinBounds,
  publishDirectWalkRoles,
  stepTable,
} from "./direct-walk-emulator.js";
import { removeDirectWalkBlock } from "./direct-walk-removal.js";
import { expectSingleUtxoWithUnit } from "./emulator/emulator-context.js";
import { expectOnchainRefusal } from "./emulator/expect-onchain-refusal.js";
import type { MissingRedeemerScenario } from "./missing-redeemer-emulator.subject.js";
import { driveReceivePurposeLanguageThread } from "./receive-purpose-language-emulator.js";

/** Drives a convicting thread to its terminal and checks the token. */
export const convictAndCheck = async (
  harness: DirectWalkHarness,
  scenario: MissingRedeemerScenario,
  label: string,
  /** The receive purpose to observe; the first convicting one otherwise. */
  observed?: SDK.DirectPurposeCoordinate,
) => {
  const references = await publishDirectWalkRoles(
    harness,
    RECEIVE_PURPOSE_LANGUAGE_DIRECT_WALK,
  );
  const run = await driveReceivePurposeLanguageThread({
    harness,
    scenario,
    references,
    ...(observed === undefined ? {} : { observed }),
  });
  expect(run.prepared.convicts).toBe(true);
  const outcome = await run.terminal();
  console.log(`RPL ${label} steps`, JSON.stringify(stepTable(run.steps)));
  expectWithinBounds(run.steps);
  expect(outcome.fraudulentHeaderHash).toBe(scenario.setup.headerHash);
  await expectSingleUtxoWithUnit(
    harness.proverLucid,
    harness.direct.fraudProof.spendingScriptAddress,
    outcome.fraudProofUnit,
  );
  return { run, outcome };
};

/** The planned custody reaches the terminal, which returns false: no
 * fraud-proof token mints and the thread stays at the terminal. */
export const expectTerminalRefusal = async (
  harness: DirectWalkHarness,
  run: Awaited<ReturnType<typeof driveReceivePurposeLanguageThread>>,
) => {
  expect(run.prepared.convicts).toBe(false);
  expectWithinBounds(run.steps);
  await expectOnchainRefusal(() => run.terminal(false), {
    refusedBy: "fraud_proofs/receive_purpose_language/terminal",
    check: /^Validator returned false$/u,
  });
  await expect(
    harness.proverLucid.utxosAtWithUnit(
      harness.direct.steps.at(-1)!.spendingScriptAddress,
      run.unit,
    ),
  ).resolves.toHaveLength(1);
};

/** Removes the convicted block and checks it left the state queue. */
export const removeConvictedBlock = async (
  harness: DirectWalkHarness,
  scenario: MissingRedeemerScenario,
) => {
  const removal = await removeDirectWalkBlock(
    harness,
    scenario.setup.headerHash,
    "receivePurposeLanguage",
  );
  expect(removal.fraudCategory).toBe("receivePurposeLanguage");
  await expect(
    harness.proverLucid.utxosAtWithUnit(
      harness.contracts.stateQueue.spendingScriptAddress,
      scenario.setup.stateQueueBlockUnit,
    ),
  ).resolves.toHaveLength(0);
  return removal;
};
