/**
 * `scriptIntegrityHashMismatch` emulator verticals from a genuine Init. An
 * accepted transaction, normal or forced, whose script integrity hash is not
 * the one its walked languages and redeemer witnesses give convicts, and the
 * normal one's block is removed. A forced rejection that records this arm for
 * a transaction whose hash is the expected one convicts, as does one that
 * records a reason ranked after phase 10 for a transaction with a mismatch.
 */
import { screenMidgardForcedTxAdmission } from "@al-ft/midgard-core";
import { describe, expect, it } from "vitest";

import {
  prepareScriptIntegrityHashMismatchProof,
  requireConvictingScriptIntegrityHashMismatchProof,
  ScriptIntegrityHashMismatchHonestLeaf,
} from "../src/script-integrity-hash-mismatch/prover.js";
import { SCRIPT_INTEGRITY_HASH_MISMATCH_DIRECT_WALK } from "../src/script-integrity-hash-mismatch/workflow.js";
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
  buildIntegritySubject,
  expectedHash,
  honestForcedShape,
  type IntegritySource,
  type IntegritySubjectShape,
  machineForcedVerdict,
  nativeScript,
  plutusScript,
  rejectedFor,
  scriptLockedEntries,
  setupIntegrityScenario,
  WRONG_HASH,
} from "./support/script-integrity-hash-mismatch-emulator.subject.js";

/** Every purpose kind: a script-locked spend, a mint, a native and a
 * MidgardV1 observer, and a protected receive output. Its walked languages
 * are PlutusV3 and MidgardV1. */
const everyPurpose = (
  integrity: IntegritySubjectShape["integrity"],
): IntegritySubjectShape => {
  const spent = plutusScript(11);
  return {
    spend: scriptLockedEntries(0x41, [spent]),
    witnesses: [spent],
    spendRedeemers: [0n],
    mints: [{ script: plutusScript(12), redeemer: true }],
    observers: [
      { script: nativeScript(1n), redeemer: false },
      { script: plutusScript(13, "MidgardV1"), redeemer: true },
    ],
    receives: [{ script: plutusScript(14), redeemer: true }],
    integrity,
  };
};

/** A forced subject L1 admission accepts: a native-only key spend
 * (`honestForcedShape`). It walks no language, so the absent hash is the
 * expected one and any other hash is a mismatch. */
const admissibleForced = (
  integrity: IntegritySubjectShape["integrity"],
): IntegritySubjectShape => {
  const shape = honestForcedShape(integrity);
  expect(screenMidgardForcedTxAdmission(buildIntegritySubject(shape))).toBe(
    null,
  );
  return shape;
};

/** Drives a convicting thread to its terminal and checks the token. */
const convictAndCheck = (
  shape: IntegritySubjectShape,
  source: IntegritySource,
) =>
  convictDirectWalk({
    walk: SCRIPT_INTEGRITY_HASH_MISMATCH_DIRECT_WALK,
    prepare: prepareScriptIntegrityHashMismatchProof,
    setup: (harness) => setupIntegrityScenario({ harness, shape, source }),
  });

describe("script-integrity-hash-mismatch genuine-Init verticals", () => {
  it("A-N: convicts an accepted transaction whose hash omits a walked language and removes its block", async () => {
    const { harness, scenario, run } = await convictAndCheck(
      everyPurpose(expectedHash("PlutusV3")),
      { kind: "normal" },
    );
    expect(run.prepared.final.facts.language_bitmap).toBe(3n);
    expect(run.prepared.mismatch).toBe(true);
    await removeDirectWalkBlock(
      harness,
      scenario.setup,
      "scriptIntegrityHashMismatch",
    );
  }, 1_800_000);

  it("A-F: convicts a forced acceptance whose hash is not the expected one", async () => {
    const { run } = await convictAndCheck(admissibleForced(WRONG_HASH), {
      kind: "forced",
      verdict: "ForcedTxValid",
    });
    expect(run.prepared.final.facts.language_bitmap).toBe(0n);
    expect(run.prepared.mismatch).toBe(true);
  }, 1_200_000);

  it("R-F: convicts a forced rejection recording this arm for the expected hash", async () => {
    const { run } = await convictAndCheck(
      admissibleForced(expectedHash()),
      rejectedFor("ScriptIntegrityHashMismatch"),
    );
    expect(run.prepared.mismatch).toBe(false);
  }, 1_200_000);

  it("R-F: convicts a forced rejection recording a phase-12 reason for a mismatch", async () => {
    const { run } = await convictAndCheck(
      admissibleForced(WRONG_HASH),
      rejectedFor("ValueNotPreserved"),
    );
    expect(run.prepared.mismatch).toBe(true);
  }, 1_200_000);

  it.each([
    {
      name: "an accepted transaction carrying the expected hash",
      shape: async () => everyPurpose(expectedHash("PlutusV3", "MidgardV1")),
      source: async (): Promise<IntegritySource> => ({ kind: "normal" }),
      mismatch: false,
    },
    {
      name: "an honest forced ScriptIntegrityHashMismatch rejection",
      shape: async () => admissibleForced(WRONG_HASH),
      source: async (): Promise<IntegritySource> => ({
        kind: "forced",
        verdict: await machineForcedVerdict(admissibleForced(WRONG_HASH)),
      }),
      mismatch: true,
    },
    {
      name: "a forced rejection recording a phase-6 reason for a mismatch",
      shape: async () => admissibleForced(WRONG_HASH),
      source: async () => rejectedFor("ScriptIntegrityHashMissing"),
      mismatch: true,
    },
  ])(
    "refuses $name: the terminal returns false",
    async (row) => {
      const harness = await makeDirectWalkHarness(
        SCRIPT_INTEGRITY_HASH_MISMATCH_DIRECT_WALK,
      );
      const scenario = await setupIntegrityScenario({
        harness,
        shape: await row.shape(),
        source: await row.source(),
      });
      await expect(
        requireConvictingScriptIntegrityHashMismatchProof({
          material: scenario.material,
          contracts: harness.direct,
          prover: harness.proverSigner.paymentKeyHash,
        }),
      ).rejects.toThrow(ScriptIntegrityHashMismatchHonestLeaf);
      const references = await publishDirectWalkRoles(
        harness,
        SCRIPT_INTEGRITY_HASH_MISMATCH_DIRECT_WALK,
      );
      const run = await driveDirectWalkThread({
        walk: SCRIPT_INTEGRITY_HASH_MISMATCH_DIRECT_WALK,
        prepare: prepareScriptIntegrityHashMismatchProof,
        harness,
        scenario,
        references,
      });
      expect(run.prepared.convicts).toBe(false);
      expect(run.prepared.mismatch).toBe(row.mismatch);
      expectWithinBounds(run.steps);
      await expectOnchainRefusal(() => run.terminal(false), {
        refusedBy: "fraud_proofs/script_integrity_hash_mismatch/terminal",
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
