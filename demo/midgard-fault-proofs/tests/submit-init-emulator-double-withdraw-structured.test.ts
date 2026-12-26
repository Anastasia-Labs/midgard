/**
 * Emulator lifecycle tests for `StructuredEvidence` and `InlineEvidence`
 * carriage in `double-withdraw/step_01` and `step_02` over two oversized
 * (> 16 KB) multi-asset + inline-datum payable `WithdrawalInfo` leaves.
 */
import { outRefLabel } from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import type { LucidEvolution, UTxO } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  buildDoubleWithdrawInit,
  buildDoubleWithdrawStep01,
  buildDoubleWithdrawStep02,
  deriveDoubleWithdrawMembership,
  planDoubleWithdrawStructuredEvidence,
} from "../src/double-withdraw/index.js";
import type { ResolvedProverSigner } from "../src/runtime.js";
import { buildCountedRoot } from "../src/transition-trace/phas.js";
import {
  FIRST_ID,
  inclusionFor,
  makeHarness as makeDoubleWithdrawHarness,
  PAYABLE_INFO,
  publishStepReferences as publishDoubleWithdrawReferences,
  SECOND_ID,
  setupBlock as setupDoubleWithdrawBlock,
} from "./submit-init-emulator-double-withdraw.setup-block.js";
import { network } from "./support/emulator/blueprints.js";
import {
  alignUnixTimeToEmulatorSlotBoundary,
  expectSingleUtxoWithUnit,
  funderPaymentKeyHash,
} from "./support/emulator/emulator-context.js";
import { makeHeader } from "./support/emulator/header-fixtures.js";
import { captureEmulatorSubmission } from "./support/emulator/measurement.js";
import { submitSetupTx } from "./support/emulator/setup-tx.submit-setup-tx.js";
import { buildAndSubmit } from "./support/submit-steps.js";

const oversizedWithdrawalInfo = (
  outRef: SDK.OutputReference,
  saltByte: string,
): SDK.WithdrawalInfo => {
  const tokenAssets = new Map<string, Map<string, bigint>>(
    Array.from({ length: 100 }, (_, i) => [
      `${i.toString(16).padStart(4, "0")}${saltByte.repeat(26)}`,
      new Map([[i.toString(16).padStart(64, "0"), BigInt(i + 1)]]),
    ]),
  );
  const payoutDatumBytes = 12_000;
  return {
    body: {
      l2_outref: outRef,
      l2_owner: "21".repeat(28),
      l2_value: new Map([["", new Map([["", 100_000_000n]])], ...tokenAssets]),
      l1_address: {
        paymentCredential: { PublicKeyCredential: ["41".repeat(28)] },
        stakeCredential: null,
      },
      l1_datum: {
        InlineDatum: {
          data: Array.from(
            { length: Math.ceil(payoutDatumBytes / 64) },
            (_, i) => saltByte.repeat(Math.min(64, payoutDatumBytes - i * 64)),
          ),
        },
      },
    },
    signature: ["51".repeat(32), "61".repeat(64)],
    validity: "WithdrawalIsValid",
  };
};

const publishStructuredDatums = async ({
  lucid,
  signer,
  datums,
}: {
  readonly lucid: LucidEvolution;
  readonly signer: ResolvedProverSigner;
  readonly datums: readonly string[];
}): Promise<UTxO[]> => {
  const published: UTxO[] = [];
  for (const datum of datums) {
    signer.selectWallet(lucid);
    const unsigned = await lucid
      .newTx()
      .pay.ToAddressWithData(
        signer.proofMaterialsAddress,
        { kind: "inline", value: datum },
        { lovelace: 100_000_000n },
      )
      .complete({ localUPLCEval: true });
    const signed = await unsigned.sign.withWallet().complete();
    const txHash = await signed.submit();
    await lucid.awaitTx(txHash);
    const utxo = (await lucid.utxosAt(signer.proofMaterialsAddress)).find(
      (candidate) => candidate.txHash === txHash && candidate.datum === datum,
    );
    if (utxo === undefined) {
      throw new Error("published structured evidence datum disappeared");
    }
    published.push(utxo);
  }
  return published;
};

describe("double-withdraw steps 01 & 02 StructuredEvidence / InlineEvidence", () => {
  it("convicts via StructuredEvidence on two oversized >16 KB payable leaves and supports InlineEvidence", async () => {
    const harness = await makeDoubleWithdrawHarness();
    const sharedOutref: SDK.OutputReference = {
      transactionId: "7e".repeat(32),
      outputIndex: 1n,
    };
    const firstInfo = oversizedWithdrawalInfo(sharedOutref, "bb");
    const secondInfo = oversizedWithdrawalInfo(sharedOutref, "cc");
    const entries: readonly (readonly [string, string])[] = [
      [
        SDKFraudProof.committedWithdrawalKeyBytes(FIRST_ID),
        SDKFraudProof.committedWithdrawalValueBytes(firstInfo),
      ],
      [
        SDKFraudProof.committedWithdrawalKeyBytes(SECOND_ID),
        SDKFraudProof.committedWithdrawalValueBytes(secondInfo),
      ],
    ];
    const counted = await buildCountedRoot(
      SDK.ROOT_DOMAINS.withdrawals,
      entries.map(([key, value]) => ({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      })),
    );
    const operatorVkey = await funderPaymentKeyHash(harness.funderLucid);
    const start =
      alignUnixTimeToEmulatorSlotBoundary(
        harness.funderLucid,
        harness.emulator.now() + 120_000,
      ) - 1;
    const setup = await submitSetupTx({
      lucid: harness.funderLucid,
      contracts: harness.contracts,
      nonceUtxo: harness.nonceUtxo,
      catalogue: harness.catalogue,
      header: {
        ...makeHeader(operatorVkey, start),
        withdrawalsRoot: counted.root,
        withdrawalCount: counted.count,
        totalEventCount: counted.count,
        transitionStepCount: counted.count,
        transitionTraceRoot: counted.root,
        eventToStepRoot: counted.root,
      },
    });
    const refs = await publishDoubleWithdrawReferences({
      lucid: harness.funderLucid,
      contracts: harness.doubleWithdraw,
    });
    const [firstInclusion, secondInclusion] = await Promise.all([
      inclusionFor({ counted, leaf: entries[0]! }),
      inclusionFor({ counted, leaf: entries[1]! }),
    ]);
    const [
      { committedWithdrawal: firstMem },
      { committedWithdrawal: secondMem },
    ] = await Promise.all([
      deriveDoubleWithdrawMembership({
        header: setup.header,
        inclusion: firstInclusion,
      }),
      deriveDoubleWithdrawMembership({
        header: setup.header,
        inclusion: secondInclusion,
      }),
    ]);
    const firstPlan = planDoubleWithdrawStructuredEvidence(firstMem);
    const secondPlan = planDoubleWithdrawStructuredEvidence(secondMem);
    expect(firstPlan.publicationDatums.length).toBeGreaterThanOrEqual(2);
    expect(secondPlan.publicationDatums.length).toBeGreaterThanOrEqual(2);
    const firstRefs = await publishStructuredDatums({
      lucid: harness.proverLucid,
      signer: harness.proverSigner,
      datums: firstPlan.publicationDatums,
    });
    const secondRefs = await publishStructuredDatums({
      lucid: harness.proverLucid,
      signer: harness.proverSigner,
      datums: secondPlan.publicationDatums,
    });

    const init = await buildAndSubmit(buildDoubleWithdrawInit, {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: harness.doubleWithdraw,
      category: harness.category,
      catalogue: {
        policyId: harness.contracts.fraudProofCatalogue.policyId,
        spendingScriptAddress:
          harness.contracts.fraudProofCatalogue.spendingScriptAddress,
        root: harness.catalogue.root,
      },
      signer: harness.proverSigner,
      fraudulentBlockOutRef: setup.fraudulentBlockOutRef,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
    const step01Capture = await captureEmulatorSubmission(
      harness.emulator,
      () =>
        buildAndSubmit(buildDoubleWithdrawStep01, {
          lucid: harness.proverLucid,
          contracts: harness.doubleWithdraw,
          categoryId: harness.category.categoryId,
          network,
          signer: harness.proverSigner,
          threadOutRef: init.nextThreadOutRef,
          stateQueueBlockOutRef: setup.fraudulentBlockOutRef,
          inclusion: firstInclusion,
          evidenceReferences: firstRefs,
          referenceScriptUtxo: refs[0],
        }),
    );
    expect(step01Capture.measurement.completeSignedBytes).toBeLessThan(16_384);

    const step02Capture = await captureEmulatorSubmission(
      harness.emulator,
      () =>
        buildAndSubmit(buildDoubleWithdrawStep02, {
          lucid: harness.proverLucid,
          contracts: harness.doubleWithdraw,
          categoryId: harness.category.categoryId,
          network,
          signer: harness.proverSigner,
          threadOutRef: step01Capture.result.nextThreadOutRef,
          stateQueueBlockOutRef: setup.fraudulentBlockOutRef,
          inclusion: secondInclusion,
          evidenceReferences: secondRefs,
          referenceScriptUtxo: refs[1],
          witnessReferenceScripts: harness.witnessReferenceScripts,
        }),
    );
    expect(step02Capture.measurement.completeSignedBytes).toBeLessThan(16_384);
    const proofUtxo = await expectSingleUtxoWithUnit(
      harness.proverLucid,
      step02Capture.result.fraudProofAddress,
      step02Capture.result.fraudProofUnit,
    );
    expect(outRefLabel(proofUtxo)).toBe(step02Capture.result.fraudProofOutRef);

    const inlineHarness = await makeDoubleWithdrawHarness();
    const inlineBlock = await setupDoubleWithdrawBlock({
      harness: inlineHarness,
      secondInfo: PAYABLE_INFO,
    });
    const inlineRefs = await publishDoubleWithdrawReferences({
      lucid: inlineHarness.funderLucid,
      contracts: inlineHarness.doubleWithdraw,
    });
    const [inc1, inc2] = await Promise.all([
      inclusionFor({
        counted: inlineBlock.counted,
        leaf: inlineBlock.entries[0]!,
      }),
      inclusionFor({
        counted: inlineBlock.counted,
        leaf: inlineBlock.entries[1]!,
      }),
    ]);
    const inlineInit = await buildAndSubmit(buildDoubleWithdrawInit, {
      lucid: inlineHarness.proverLucid,
      blueprint: inlineHarness.realBlueprint,
      network,
      contracts: inlineHarness.doubleWithdraw,
      category: inlineHarness.category,
      catalogue: {
        policyId: inlineHarness.contracts.fraudProofCatalogue.policyId,
        spendingScriptAddress:
          inlineHarness.contracts.fraudProofCatalogue.spendingScriptAddress,
        root: inlineHarness.catalogue.root,
      },
      signer: inlineHarness.proverSigner,
      fraudulentBlockOutRef: inlineBlock.setup.fraudulentBlockOutRef,
      witnessReferenceScripts: inlineHarness.witnessReferenceScripts,
    });
    const inlineStep01 = await buildAndSubmit(buildDoubleWithdrawStep01, {
      lucid: inlineHarness.proverLucid,
      contracts: inlineHarness.doubleWithdraw,
      categoryId: inlineHarness.category.categoryId,
      network,
      signer: inlineHarness.proverSigner,
      threadOutRef: inlineInit.nextThreadOutRef,
      stateQueueBlockOutRef: inlineBlock.setup.fraudulentBlockOutRef,
      inclusion: inc1,
      membershipCarriageMode: "inline",
      referenceScriptUtxo: inlineRefs[0],
    });
    const inlineStep02 = await buildAndSubmit(buildDoubleWithdrawStep02, {
      lucid: inlineHarness.proverLucid,
      contracts: inlineHarness.doubleWithdraw,
      categoryId: inlineHarness.category.categoryId,
      network,
      signer: inlineHarness.proverSigner,
      threadOutRef: inlineStep01.nextThreadOutRef,
      stateQueueBlockOutRef: inlineBlock.setup.fraudulentBlockOutRef,
      inclusion: inc2,
      membershipCarriageMode: "inline",
      referenceScriptUtxo: inlineRefs[1],
      witnessReferenceScripts: inlineHarness.witnessReferenceScripts,
    });
    await expectSingleUtxoWithUnit(
      inlineHarness.proverLucid,
      inlineStep02.fraudProofAddress,
      inlineStep02.fraudProofUnit,
    );
  }, 600_000);
});
