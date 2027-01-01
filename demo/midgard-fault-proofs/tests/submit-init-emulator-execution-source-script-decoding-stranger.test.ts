/**
 * `executionSourceScriptDecoding` steps against a party that is not the
 * thread's prover. An honest prover opens the thread from a genuine Init and
 * step-01; a funded stranger then builds the event selection directly
 * against the chain, keeping the honest prover as the thread's
 * `fraud_prover` and signing only with its own key. The validator refuses
 * the stranger, and the honest prover's own transition then lands on the
 * untouched thread and the thread convicts.
 */
import { generateEmulatorAccount, Lucid } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { EXECUTION_SOURCE_SCRIPT_DECODING_DIRECT_WALK } from "../src/execution-source-script-decoding/index.js";
import { resolveProverSigner } from "../src/runtime.js";
import { strangerTransition } from "./support/direct-purpose-stranger.js";
import {
  driveDirectWalkThread,
  makeDirectWalkHarness,
  publishDirectWalkRoles,
} from "./support/direct-walk-emulator.js";
import { network } from "./support/emulator/blueprints.js";
import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { prepareExecutionSourceScriptDecodingPlan } from "./support/execution-source-script-decoding-emulator.js";
import {
  honestForcedObserverShape,
  setupMissingRedeemerScenario,
} from "./support/missing-redeemer-emulator.subject.js";
import { submitDirectPurposeTransition } from "./support/submit-steps.direct-purpose.js";

const STRANGER_FUNDING_LOVELACE = 1_000_000_000n;

describe("execution-source-script-decoding steps against a stranger key", () => {
  it("refuses a stranger at the event selection, and the prover's own step lands", async () => {
    const harness = await makeDirectWalkHarness(
      EXECUTION_SOURCE_SCRIPT_DECODING_DIRECT_WALK,
    );
    const references = await publishDirectWalkRoles(
      harness,
      EXECUTION_SOURCE_SCRIPT_DECODING_DIRECT_WALK,
    );
    const scenario = await setupMissingRedeemerScenario({
      harness,
      shape: honestForcedObserverShape(5),
      source: {
        kind: "forced",
        verdict: {
          ForcedTxInvalid: {
            reason: {
              ExecutionNativeScriptMalformed: {
                purpose_kind: 2n,
                purpose_index: 0n,
              },
            },
          },
        },
      },
    });
    const run = await driveDirectWalkThread({
      walk: EXECUTION_SOURCE_SCRIPT_DECODING_DIRECT_WALK,
      prepare: prepareExecutionSourceScriptDecodingPlan,
      harness,
      scenario,
      references,
      transitions: () => [],
    });

    const stranger = generateEmulatorAccount({ lovelace: 0n });
    const strangerLucid = await Lucid(harness.emulator, "Custom");
    const strangerSigner = resolveProverSigner({
      network,
      walletSeedPhrase: stranger.seedPhrase,
    });
    strangerSigner.selectWallet(strangerLucid);
    const funding = await harness.funderLucid
      .newTx()
      .pay.ToAddress(strangerSigner.address, {
        lovelace: STRANGER_FUNDING_LOVELACE,
      })
      .complete();
    await harness.funderLucid.awaitTx(
      await (await funding.sign.withWallet().complete()).submit(),
    );
    expect(strangerSigner.paymentKeyHash).not.toBe(
      harness.proverSigner.paymentKeyHash,
    );
    const [transition] = run.prepared.transitions;
    expect(transition!.role).toBe("bindEvent");
    await expectOnchainRefusal(() =>
      strangerTransition(
        {
          harness,
          scenario,
          reference: (role) => references.get(role)!.utxo,
          strangerLucid,
          strangerSigner,
        },
        run.custody,
        run.thread,
        transition!,
      ),
    );
    const { thread } = await submitDirectPurposeTransition(
      run.custody,
      run.thread,
      transition!,
    );
    const outcome = await run.terminal(true, thread);
    expect(outcome.fraudulentHeaderHash).toBe(scenario.setup.headerHash);
  }, 2_400_000);
});
