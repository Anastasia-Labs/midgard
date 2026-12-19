/**
 * `executionNativeScriptInvalid` emulator verticals from a genuine Init. An
 * accepted transaction, normal or forced, whose observer's native script
 * evaluates false convicts, and the normal one's block is removed. A forced
 * rejection recording `ExecutionNativeScriptFalse` at an observer whose
 * script holds convicts, as does one recording a reason ranked after native
 * evaluation for a transaction whose native script is false. The honest
 * rejection, an accepted transaction whose script holds, and a rejection
 * recording an earlier reason all reach the terminal, which returns false.
 */
import { describe, expect, it } from "vitest";

import {
  ExecutionNativeScriptInvalidHonestLeaf,
  prepareExecutionNativeScriptInvalidProof,
  requireConvictingExecutionNativeScriptInvalidProof,
} from "../src/execution-native-script-invalid/prover.js";
import { EXECUTION_NATIVE_SCRIPT_INVALID_DIRECT_WALK } from "../src/execution-native-script-invalid/workflow.js";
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
  admissibleNativeObservers,
  machineNativeVerdict,
  native,
  nativeFalseAt,
  type NativeSource,
  type NativeSubjectShape,
  PAYER,
  setupNativeScenario,
  sig,
  signingKey,
} from "./support/execution-native-script-invalid-emulator.subject.js";
import { rejectedFor } from "./support/script-integrity-hash-mismatch-emulator.subject.js";

const COSIGNER = signingKey(1);
const ABSENT = signingKey(2);

/** Signed by the payer, but valid only from slot 100: false for a
 * transaction valid from slot 0. */
const NOT_YET = native({
  type: "all",
  scripts: [sig(PAYER), { type: "after", slot: 100n }],
});
/** An absent key or an upper bound below 10: false without an upper bound. */
const NEITHER = native({
  type: "any",
  scripts: [sig(ABSENT), { type: "before", slot: 10n }],
});
/** Two of the payer, the co-signer and an absent key: holds. */
const TWO_OF_THREE = native({
  type: "atLeast",
  required: 2n,
  scripts: [sig(PAYER), sig(ABSENT), sig(COSIGNER)],
});

const notYetShape = () =>
  admissibleNativeObservers([NOT_YET], { validityStart: 0n });
const neitherShape = () => admissibleNativeObservers([NEITHER]);
const twoOfThreeShape = () =>
  admissibleNativeObservers([TWO_OF_THREE], { signers: [COSIGNER] });

const OBSERVER = { kind: 2n, index: 0n };

/** Drives a convicting thread to its terminal and checks the token. */
const convictAndCheck = (shape: NativeSubjectShape, source: NativeSource) =>
  convictDirectWalk({
    walk: EXECUTION_NATIVE_SCRIPT_INVALID_DIRECT_WALK,
    prepare: prepareExecutionNativeScriptInvalidProof,
    setup: (harness) => setupNativeScenario({ harness, shape, source }),
  });

const evaluated = (satisfied: boolean) => ({
  Evaluated: { coordinate: OBSERVER, satisfied },
});

describe("execution-native-script-invalid genuine-Init verticals", () => {
  it("A-N: convicts an accepted transaction whose observer's native script is not yet valid and removes its block", async () => {
    const { harness, scenario, run } = await convictAndCheck(notYetShape(), {
      kind: "normal",
    });
    expect(run.prepared.final.fact).toStrictEqual(evaluated(false));
    await removeDirectWalkBlock(
      harness,
      scenario.setup,
      "executionNativeScriptInvalid",
    );
  }, 1_800_000);

  it("A-F: convicts a forced acceptance whose observer's native script is false", async () => {
    const { scenario, run } = await convictAndCheck(neitherShape(), {
      kind: "forced",
      verdict: "ForcedTxValid",
    });
    expect(scenario.block.txInclusion).toBeNull();
    expect(run.prepared.final.fact).toStrictEqual(evaluated(false));
  }, 1_200_000);

  it("R-F: convicts a forced rejection recording ExecutionNativeScriptFalse at an observer whose script holds", async () => {
    const { run } = await convictAndCheck(
      twoOfThreeShape(),
      rejectedFor(nativeFalseAt(2n, 0n)),
    );
    expect(run.prepared.final.fact).toStrictEqual(evaluated(true));
  }, 1_200_000);

  it("R-F: convicts a forced rejection recording a phase-12 reason for a native script that is false", async () => {
    const { run } = await convictAndCheck(
      neitherShape(),
      rejectedFor("ValueNotPreserved"),
    );
    expect(run.prepared.final.fact).toStrictEqual(evaluated(false));
  }, 1_200_000);

  it.each([
    {
      name: "the node's own ExecutionNativeScriptFalse rejection",
      shape: notYetShape,
      source: async (): Promise<NativeSource> => {
        const verdict = await machineNativeVerdict(notYetShape());
        expect(verdict).toStrictEqual({
          ForcedTxInvalid: { reason: nativeFalseAt(2n, 0n) },
        });
        return { kind: "forced", verdict };
      },
      satisfied: false,
    },
    {
      name: "an accepted transaction whose native script holds",
      shape: twoOfThreeShape,
      source: async (): Promise<NativeSource> => ({ kind: "normal" }),
      satisfied: true,
    },
    {
      name: "a forced rejection recording an earlier reason for a false native script",
      shape: neitherShape,
      source: async () => rejectedFor("FeeBelowMinimum"),
      satisfied: false,
    },
  ])(
    "refuses $name: the terminal returns false",
    async (row) => {
      const harness = await makeDirectWalkHarness(
        EXECUTION_NATIVE_SCRIPT_INVALID_DIRECT_WALK,
      );
      const scenario = await setupNativeScenario({
        harness,
        shape: row.shape(),
        source: await row.source(),
      });
      await expect(
        requireConvictingExecutionNativeScriptInvalidProof({
          material: scenario.material,
          contracts: harness.direct,
          prover: harness.proverSigner.paymentKeyHash,
          entry: { Observe: OBSERVER },
        }),
      ).rejects.toThrow(ExecutionNativeScriptInvalidHonestLeaf);
      const references = await publishDirectWalkRoles(
        harness,
        EXECUTION_NATIVE_SCRIPT_INVALID_DIRECT_WALK,
      );
      const run = await driveDirectWalkThread({
        walk: EXECUTION_NATIVE_SCRIPT_INVALID_DIRECT_WALK,
        prepare: (input) =>
          prepareExecutionNativeScriptInvalidProof({
            ...input,
            entry: { Observe: OBSERVER },
          }),
        harness,
        scenario,
        references,
      });
      expect(run.prepared.convicts).toBe(false);
      expect(run.prepared.final.fact).toStrictEqual(evaluated(row.satisfied));
      expectWithinBounds(run.steps);
      await expectOnchainRefusal(() => run.terminal(false), {
        refusedBy: "fraud_proofs/execution_native_script_invalid/terminal",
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
