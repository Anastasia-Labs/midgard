import { outRefLabel } from "@al-ft/midgard-core/out-ref";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { detectTransitionTraceFaults } from "../src/transition-trace/detect.js";
import { buildCountedRoot } from "../src/transition-trace/phas.js";
import { buildTransitionTraceProof } from "../src/transition-trace/submit.submit-transition-trace-proof.js";
import {
  alignedHeaderStart,
  removeAndAssertPermanentProof,
} from "./submit-init-emulator-transition-trace-subvariants.remove-and-assert-permanent-proof.js";
import {
  firstThreadUtxo,
  makeHarness,
  reconstruct,
  setupWithdrawalChallenge,
  withdrawalIdFor,
  withdrawalInfo,
} from "./submit-init-emulator-transition-trace-subvariants.setup-challenge.js";
import { network } from "./support/emulator/blueprints.js";
import { funderPaymentKeyHash } from "./support/emulator/emulator-context.js";
import { FAMILY_HISTORY_HEADER_LEAD_MS } from "./support/emulator/family-history.js";
import {
  makeHeader,
  transitionTraceDaEntry,
  withCommitSlot,
} from "./support/emulator/header-fixtures.js";
import { submitTurns } from "./support/submit-steps.js";

describe("transition_trace Wave-1 StructuredCarriage direct NoOp emulator", () => {
  it("convicts InvalidWithdrawalNoOpTransition fee mismatch end-to-end via route_v1 Arm 1 + compact direct datum", async () => {
    const harnessed = await makeHarness();
    const { harness, history } = harnessed;
    const startTime = await alignedHeaderStart(
      harness,
      FAMILY_HISTORY_HEADER_LEAD_MS,
    );
    const withdrawalId = withdrawalIdFor(history);
    const eventKey: SDK.EventKey = {
      WithdrawalEventKey: { withdrawal_id: withdrawalId },
    };
    const withdrawals: SDKDa.DaPayloadEntry[] = [
      [
        Data.to(withdrawalId, SDK.OutputReference),
        SDKFraudProof.committedWithdrawalValueBytes(
          withdrawalInfo("IncorrectWithdrawalSignature"),
        ),
      ],
    ];
    const transitionTrace = [
      transitionTraceDaEntry({
        key: 0n,
        keySchema: Data.Integer() as never,
        value: {
          schema_version: 1n,
          step_index: 0n,
          event_key: eventKey,
          phase: "Withdrawal",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 500_000n,
        } satisfies SDK.TransitionStep,
        valueSchema: SDK.TransitionStepSchema,
      }),
    ];
    const eventToStep = [
      transitionTraceDaEntry({
        key: eventKey,
        keySchema: SDK.EventKeySchema,
        value: { step_index: 0n, phase: "Withdrawal" },
        valueSchema: SDK.EventToStepValueSchema,
      }),
    ];
    const counted = (
      domain: SDK.RootDomain,
      entries: readonly SDKDa.DaPayloadEntry[],
    ) =>
      buildCountedRoot(
        domain,
        entries.map(([key, value]) => ({
          key: Buffer.from(key, "hex"),
          value: Buffer.from(value, "hex"),
        })),
      );
    const header = withCommitSlot(harness.contracts.l1SlotConfig, {
      ...makeHeader(await funderPaymentKeyHash(harness.funderLucid), startTime),
      withdrawalsRoot: (
        await counted(SDK.ROOT_DOMAINS.withdrawals, withdrawals)
      ).root,
      transitionTraceRoot: (
        await counted(SDK.ROOT_DOMAINS.transitionTrace, transitionTrace)
      ).root,
      eventToStepRoot: (
        await counted(SDK.ROOT_DOMAINS.eventToStep, eventToStep)
      ).root,
      withdrawalCount: 1n,
      totalEventCount: 1n,
      transitionStepCount: 1n,
    });
    const { lifecycle } = await setupWithdrawalChallenge({
      ...harnessed,
      header,
      inclusionTime: header.endTime,
    });
    const reconstruction = await reconstruct({
      header,
      withdrawals,
      transitionTrace,
      eventToStep,
    });
    const detection = (await detectTransitionTraceFaults(reconstruction)).find(
      (d) => d.invariant === "invalid_withdrawal_is_no_op",
    );
    expect(detection?.buildable).toBe(true);
    if (!detection?.buildable) throw new Error("expected buildable NoOp fault");
    const proofResult = await submitTurns(buildTransitionTraceProof, {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      deploymentInfo: lifecycle.deploymentInfo,
      network,
      signer: harness.proverSigner,
      threadOutRef: outRefLabel(
        await firstThreadUtxo({ harness, init: lifecycle.init }),
      ),
      proof: detection.proof,
      useStructuredCarriage: true,
      publishCarriage: true,
      witnessReferenceScripts: harness.witnessReferenceScripts,
      awaitConfirmation: true,
    });
    await removeAndAssertPermanentProof({
      harness,
      setup: lifecycle.setup,
      deploymentInfo: lifecycle.deploymentInfo,
      proofResult,
    });
  }, 180_000);
});
