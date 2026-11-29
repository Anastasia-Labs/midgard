/**
 * `executionSourceScriptDecoding` custody refuses a forged successor at every
 * role: from a genuine Init, step-01 is first built paying the event
 * selection the state the terminal reads, and refused; the event selection
 * is built paying the terminal the state step-01 pays, and refused before
 * the honest transition advances the thread; the terminal is built paying
 * the fraud-proof token a datum naming another prover and refused before the
 * honest terminal convicts. Every forgery is a raw transaction built against
 * the real role scripts.
 */
import type * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { describe, expect, it } from "vitest";

import type { DirectPurposeRole } from "../src/direct-purpose-family/family.js";
import { buildDirectPurposeTransition } from "../src/direct-purpose-family/submit.js";
import { EXECUTION_SOURCE_SCRIPT_DECODING_DIRECT_WALK } from "../src/execution-source-script-decoding/index.js";
import {
  forgedStep01,
  forgedTerminal,
} from "./support/direct-purpose-forged-successor.js";
import {
  driveDirectWalkThread,
  makeDirectWalkHarness,
  publishDirectWalkRoles,
} from "./support/direct-walk-emulator.js";
import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { prepareExecutionSourceScriptDecodingPlan } from "./support/execution-source-script-decoding-emulator.js";
import {
  honestForcedObserverShape,
  setupMissingRedeemerScenario,
} from "./support/missing-redeemer-emulator.subject.js";
import { submitDirectPurposeTransition } from "./support/submit-steps.direct-purpose.js";

describe("execution-source-script-decoding forged successor refusal", () => {
  it.each([
    "ExecutionNativeScriptMalformed",
    "ExecutionNativeScriptNodeLimit",
    "ExecutionNativeScriptDepthLimit",
  ] as const)(
    "refuses a forged successor at every role of a rejection recording %s",
    async (arm) => {
      const harness = await makeDirectWalkHarness(
        EXECUTION_SOURCE_SCRIPT_DECODING_DIRECT_WALK,
      );
      const references = await publishDirectWalkRoles(
        harness,
        EXECUTION_SOURCE_SCRIPT_DECODING_DIRECT_WALK,
      );
      const reference = (role: DirectPurposeRole) => references.get(role)!.utxo;
      const scenario = await setupMissingRedeemerScenario({
        harness,
        shape: honestForcedObserverShape(5),
        source: {
          kind: "forced",
          verdict: {
            ForcedTxInvalid: {
              reason: {
                [arm]: { purpose_kind: 2n, purpose_index: 0n },
              } as SDK.RejectionReason,
            },
          },
        },
      });
      const refused: DirectPurposeRole[] = [];
      const run = await driveDirectWalkThread({
        walk: EXECUTION_SOURCE_SCRIPT_DECODING_DIRECT_WALK,
        prepare: prepareExecutionSourceScriptDecodingPlan,
        harness,
        scenario,
        references,
        transitions: () => [],
        beforeStep01: async ({ thread, unit, prepared }) => {
          // The state the terminal reads, one role early.
          await expectOnchainRefusal(() =>
            forgedStep01(
              harness,
              scenario,
              reference("step01"),
              thread,
              unit,
              prepared.transitions[0]!.datum,
            ),
          );
          refused.push("step01");
        },
      });
      const [transition] = run.prepared.transitions;
      expect(run.prepared.transitions).toHaveLength(1);
      // The state step-01 paid, carried on to the terminal.
      const forged = run.thread.datum!;
      expect(forged).not.toBe(transition!.datum);
      const built = await buildDirectPurposeTransition(
        run.custody,
        run.thread,
        transition!,
        {
          datum: forged,
          redeemer: (args) =>
            transition!.redeemer({
              ...args,
              ctx: {
                ...args.ctx,
                outputs: args.ctx.outputs.map((output) =>
                  output.datum === forged
                    ? { ...output, datum: transition!.datum }
                    : output,
                ),
              },
            }),
        },
      );
      await expectOnchainRefusal(() => built.complete());
      const { thread } = await submitDirectPurposeTransition(
        run.custody,
        run.thread,
        transition!,
      );
      refused.push(transition!.role);
      await expectOnchainRefusal(() =>
        forgedTerminal(harness, reference("terminal"), thread, run.unit),
      );
      refused.push("terminal");
      const outcome = await run.terminal(true, thread);
      expect(outcome.fraudulentHeaderHash).toBe(scenario.setup.headerHash);
      expect(new Set(refused)).toStrictEqual(
        new Set(SDKFraudProof.EXECUTION_SOURCE_SCRIPT_DECODING_ROLE_ORDER),
      );
    },
    2_400_000,
  );
});
