/**
 * `unusedScriptWitness` emulator verticals from a genuine Init. An accepted
 * transaction, normal or forced, carrying a field-6 witness that is not the
 * executed source of its script hash convicts, and the normal one's block is
 * removed. A forced rejection recording this arm for a witness that is used,
 * or that field 6 does not carry, convicts, as does one recording a reason
 * ranked after the unused-witness audit for a transaction with an unused
 * witness.
 */
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import {
  prepareUnusedScriptWitnessProof,
  requireConvictingUnusedScriptWitnessProof,
  UnusedScriptWitnessHonestLeaf,
} from "../src/unused-script-witness/prover.js";
import { UNUSED_SCRIPT_WITNESS_DIRECT_WALK } from "../src/unused-script-witness/workflow.js";
import { convictDirectWalk } from "./support/direct-walk-conviction.js";
import {
  driveDirectWalkThread,
  expectWithinBounds,
  makeDirectWalkHarness,
  publishDirectWalkRoles,
} from "./support/direct-walk-emulator.js";
import { removeDirectWalkBlock } from "./support/direct-walk-removal.js";
import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import {
  type IntegritySource,
  type IntegritySubjectShape,
  machineForcedVerdict,
  plutusScript,
  rejectedFor,
  setupIntegrityScenario,
} from "./support/script-integrity-hash-mismatch-emulator.subject.js";
import {
  admissibleForcedWith,
  EVERY_PURPOSE_FIRST_EXTRA,
  everyPurposeWith,
  holdingNativeScript,
  nativeLockedForced,
} from "./support/unused-script-witness-emulator.subject.js";

const witnessReason = (script_index: bigint): SDKCore.RejectionReason => ({
  UnusedScriptWitness: { script_index },
});

/** Drives a convicting thread to its terminal and checks the token. */
const convictAndCheck = (
  shape: IntegritySubjectShape,
  source: IntegritySource,
) =>
  convictDirectWalk({
    walk: UNUSED_SCRIPT_WITNESS_DIRECT_WALK,
    prepare: prepareUnusedScriptWitnessProof,
    setup: (harness) => setupIntegrityScenario({ harness, shape, source }),
  });

describe("unused-script-witness genuine-Init verticals", () => {
  it("A-N: convicts an accepted transaction carrying a witness no purpose executes and removes its block", async () => {
    const { harness, scenario, run } = await convictAndCheck(
      everyPurposeWith([plutusScript(15)]),
      { kind: "normal" },
    );
    expect(run.prepared.scriptIndex).toBe(EVERY_PURPOSE_FIRST_EXTRA);
    expect(run.prepared.unused).toBe(true);
    await removeDirectWalkBlock(harness, scenario.setup, "unusedScriptWitness");
  }, 1_800_000);

  it("A-F: convicts a forced acceptance carrying an unused native witness that holds", async () => {
    const { run } = await convictAndCheck(
      admissibleForcedWith([holdingNativeScript(2)]),
      { kind: "forced", verdict: "ForcedTxValid" },
    );
    expect(run.prepared.scriptIndex).toBe(0n);
    expect(run.prepared.unused).toBe(true);
  }, 1_200_000);

  it("R-F: convicts a forced rejection recording this arm for a used witness", async () => {
    const { run } = await convictAndCheck(
      nativeLockedForced(),
      rejectedFor(witnessReason(0n)),
    );
    expect(run.prepared.scriptIndex).toBe(0n);
    expect(run.prepared.unused).toBe(false);
  }, 1_200_000);

  it("R-F: convicts a forced rejection recording this arm past the last witness", async () => {
    const { run } = await convictAndCheck(
      nativeLockedForced(),
      rejectedFor(witnessReason(3n)),
    );
    expect(run.prepared.scriptIndex).toBe(3n);
    expect(run.prepared.selection).toBe(null);
    expect(run.prepared.unused).toBe(false);
  }, 1_200_000);

  it("R-F: convicts a forced rejection recording a phase-12 reason for an unused witness", async () => {
    const { run } = await convictAndCheck(
      admissibleForcedWith([holdingNativeScript(2)]),
      rejectedFor("ValueNotPreserved"),
    );
    expect(run.prepared.scriptIndex).toBe(0n);
    expect(run.prepared.unused).toBe(true);
  }, 1_200_000);

  it.each([
    {
      name: "an accepted transaction whose every witness is used",
      shape: () => everyPurposeWith(),
      source: async (): Promise<IntegritySource> => ({ kind: "normal" }),
      scriptIndex: 0n,
      unused: false,
    },
    {
      name: "an honest forced UnusedScriptWitness rejection",
      shape: () => admissibleForcedWith([holdingNativeScript(2)]),
      source: async (): Promise<IntegritySource> => {
        const verdict = await machineForcedVerdict(
          admissibleForcedWith([holdingNativeScript(2)]),
        );
        expect(verdict).toStrictEqual({
          ForcedTxInvalid: { reason: witnessReason(0n) },
        });
        return { kind: "forced", verdict };
      },
      scriptIndex: 0n,
      unused: true,
    },
    {
      name: "a forced rejection recording an earlier reason for an unused witness",
      shape: () => admissibleForcedWith([holdingNativeScript(2)]),
      source: async () => rejectedFor("FeeBelowMinimum"),
      scriptIndex: 0n,
      unused: true,
    },
  ])(
    "refuses $name: the terminal returns false",
    async (row) => {
      const harness = await makeDirectWalkHarness(
        UNUSED_SCRIPT_WITNESS_DIRECT_WALK,
      );
      const scenario = await setupIntegrityScenario({
        harness,
        shape: row.shape(),
        source: await row.source(),
      });
      await expect(
        requireConvictingUnusedScriptWitnessProof({
          material: scenario.material,
          contracts: harness.direct,
          prover: harness.proverSigner.paymentKeyHash,
          scriptIndex: row.scriptIndex,
        }),
      ).rejects.toThrow(UnusedScriptWitnessHonestLeaf);
      const references = await publishDirectWalkRoles(
        harness,
        UNUSED_SCRIPT_WITNESS_DIRECT_WALK,
      );
      const run = await driveDirectWalkThread({
        walk: UNUSED_SCRIPT_WITNESS_DIRECT_WALK,
        prepare: (input) =>
          prepareUnusedScriptWitnessProof({
            ...input,
            scriptIndex: row.scriptIndex,
          }),
        harness,
        scenario,
        references,
      });
      expect(run.prepared.convicts).toBe(false);
      expect(run.prepared.unused).toBe(row.unused);
      expectWithinBounds(run.steps);
      await expectOnchainRefusal(() => run.terminal(false), {
        refusedBy: "fraud_proofs/unused_script_witness/terminal",
        check: /^Validator returned false$/u,
      });
      await expect(
        harness.proverLucid.utxosAtWithUnit(
          harness.direct.steps.at(-1)!.spendingScriptAddress,
          run.unit,
        ),
      ).resolves.toHaveLength(1);
    },
    1_200_000,
  );
});
