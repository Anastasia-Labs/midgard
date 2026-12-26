/**
 * Emulator lifecycle tests for `withdrawn-reference-input` Wave-2 upgrades:
 *
 * 1. `step_01` `PublishedChunkInclusion` via `mpf_chunked_verify` (matching
 *    `WithdrawnInput.hs` `nativeTxStep`), paired with `step_03`
 *    `StructuredEvidence` over an oversized (> 16 KB) multi-asset + inline
 *    datum `WithdrawalInfo` split across multiple reference UTxOs.
 * 2. `step_03` `InlineEvidence` envelope and fail-closed refusal when published
 *    `evidenceReferences` do not match the committed membership proof.
 */
import {
  computeMidgardNativeTxId,
  encodeMidgardNativeTxCanonical,
  outRefLabel,
} from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import type { LucidEvolution, UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import type { ResolvedProverSigner } from "../src/runtime.js";
import { buildCountedRoot } from "../src/transition-trace/phas.js";
import {
  buildWithdrawnReferenceInputInit,
  buildWithdrawnReferenceInputStep01,
  buildWithdrawnReferenceInputStep02,
  buildWithdrawnReferenceInputStep03,
  planWithdrawnReferenceInputStructuredEvidence,
  prepareWithdrawnReferenceInput,
} from "../src/withdrawn-reference-input/index.js";
import { network } from "./support/emulator/blueprints.js";
import {
  alignUnixTimeToEmulatorSlotBoundary,
  expectSingleUtxoWithUnit,
  funderPaymentKeyHash,
  registerChunkedVerifyRewardAccount,
} from "./support/emulator/emulator-context.js";
import { makeFaultProofEmulatorHarness } from "./support/emulator/harness.js";
import {
  makeHeader,
  withCommitSlot,
} from "./support/emulator/header-fixtures.js";
import { captureEmulatorSubmission } from "./support/emulator/measurement.js";
import { l2TransactionSourceCbor as l2TransactionSourceCborV1 } from "./support/emulator/native-tx.js";
import { submitSetupTx } from "./support/emulator/setup-tx.submit-setup-tx.js";
import { decodingSubjectTransaction } from "./support/native-script-decoding-emulator.build-decoding-ledger-fixture.js";
import {
  buildAndSubmit,
  publishProofChunks,
  submitTurns,
} from "./support/submit-steps.js";
import {
  makeWithdrawnReferenceInputEmulatorHarness,
  publishWithdrawnReferenceInputReferenceScripts,
  setupWithdrawnReferenceInputScenario,
  WITHDRAWN_REFERENCE_INPUT_ACCUSED_OUTREF,
} from "./support/withdrawn-reference-input-emulator.setup-withdrawn-reference-input-unchecked-scenario.js";

const oversizedWithdrawalInfo = (
  outRef: SDK.MidgardTxInput,
): SDK.WithdrawalInfo => {
  const tokenAssets = new Map<string, Map<string, bigint>>(
    Array.from({ length: 100 }, (_, i) => [
      `${i.toString(16).padStart(4, "0")}${"aa".repeat(26)}`,
      new Map([[i.toString(16).padStart(64, "0"), BigInt(i + 1)]]),
    ]),
  );
  const payoutDatumBytes = 12_000;
  return {
    body: {
      l2_outref: {
        transactionId: outRef.tx_id,
        outputIndex: outRef.output_index,
      },
      l2_owner: "55".repeat(28),
      l2_value: new Map([["", new Map([["", 100_000_000n]])], ...tokenAssets]),
      l1_address: {
        paymentCredential: { PublicKeyCredential: ["66".repeat(28)] },
        stakeCredential: null,
      },
      l1_datum: {
        InlineDatum: {
          data: Array.from(
            { length: Math.ceil(payoutDatumBytes / 64) },
            (_, i) => "ab".repeat(Math.min(64, payoutDatumBytes - i * 64)),
          ),
        },
      },
    },
    signature: ["77".repeat(32), "88".repeat(64)],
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

describe("withdrawn-reference-input PublishedChunkInclusion and StructuredEvidence", () => {
  it("convicts via step-01 PublishedChunkInclusion and step-03 StructuredEvidence on an oversized >16 KB withdrawal", async () => {
    const harness = await makeFaultProofEmulatorHarness({
      contractOptions: {
        realWithdrawnReferenceInput: true,
        alwaysFraudProofCatalogue: true,
      },
      registerAdditionalRewardAccounts: registerChunkedVerifyRewardAccount,
    });
    const family = harness.contracts.withdrawnReferenceInput!;
    const category = harness.catalogue.categories.withdrawnReferenceInput!;

    const accusedTx = decodingSubjectTransaction({
      referenceInputCbors: [
        SDKFraudProof.encodeMidgardTxInputCanonical(
          WITHDRAWN_REFERENCE_INPUT_ACCUSED_OUTREF,
        ),
      ],
      fee: 1_000n,
    });
    const decoyTx = decodingSubjectTransaction({
      referenceInputCbors: [
        SDKFraudProof.encodeMidgardTxInputCanonical({
          tx_id: "cd".repeat(32),
          output_index: 1n,
        }),
      ],
      fee: 2_000n,
    });
    const accusedTxId = computeMidgardNativeTxId(accusedTx).toString("hex");
    const decoyTxId = computeMidgardNativeTxId(decoyTx).toString("hex");
    const countedTransactions = await buildCountedRoot(
      SDK.ROOT_DOMAINS.transactionsV1,
      [
        {
          key: Buffer.from(accusedTxId, "hex"),
          value: Buffer.from(l2TransactionSourceCborV1(accusedTx), "hex"),
        },
        {
          key: Buffer.from(decoyTxId, "hex"),
          value: Buffer.from(l2TransactionSourceCborV1(decoyTx), "hex"),
        },
      ],
    );
    const withdrawal: SDK.WithdrawalEvent = {
      id: { transactionId: "42".repeat(32), outputIndex: 0n },
      info: oversizedWithdrawalInfo(WITHDRAWN_REFERENCE_INPUT_ACCUSED_OUTREF),
    };
    const countedWithdrawals = await buildCountedRoot(
      SDK.ROOT_DOMAINS.withdrawals,
      [
        {
          key: Buffer.from(
            SDKFraudProof.committedWithdrawalKeyBytes(withdrawal.id),
            "hex",
          ),
          value: Buffer.from(
            SDKFraudProof.committedWithdrawalValueBytes(withdrawal.info),
            "hex",
          ),
        },
      ],
    );
    const funderKeyHash = await funderPaymentKeyHash(harness.funderLucid);
    const startTime =
      alignUnixTimeToEmulatorSlotBoundary(
        harness.funderLucid,
        harness.emulator.now() + 120_000,
      ) - 1;
    const header = withCommitSlot(harness.contracts.l1SlotConfig, {
      ...makeHeader(funderKeyHash, startTime, countedTransactions.root, 2n),
      withdrawalsRoot: countedWithdrawals.root,
      withdrawalCount: 1n,
      totalEventCount: 3n,
      transitionStepCount: 3n,
    });
    const prepared = await prepareWithdrawnReferenceInput({
      header,
      blockTxs: [
        {
          nodeTxId: accusedTxId,
          txCbor: encodeMidgardNativeTxCanonical(accusedTx).toString("hex"),
        },
        {
          nodeTxId: decoyTxId,
          txCbor: encodeMidgardNativeTxCanonical(decoyTx).toString("hex"),
        },
      ],
      withdrawals: [withdrawal],
      accusedTxId,
    });
    expect(prepared.txInclusion.txMembershipProof.length).toBeGreaterThan(0);

    const setup = await submitSetupTx({
      lucid: harness.funderLucid,
      contracts: harness.contracts,
      nonceUtxo: harness.nonceUtxo,
      catalogue: harness.catalogue,
      header,
    });
    const [step01Ref, step02Ref, step03Ref] =
      await publishWithdrawnReferenceInputReferenceScripts({
        lucid: harness.funderLucid,
        contracts: family,
      });

    const publishedProof = await publishProofChunks({
      lucid: harness.proverLucid,
      signer: harness.proverSigner,
      proofCbor: prepared.txInclusion.txMembershipProofCbor,
    });
    expect(publishedProof.chunks.length).toBeGreaterThan(0);

    const init = await buildAndSubmit(buildWithdrawnReferenceInputInit, {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: family,
      category,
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
        buildAndSubmit(buildWithdrawnReferenceInputStep01, {
          lucid: harness.proverLucid,
          blueprint: harness.realBlueprint,
          contracts: family,
          categoryId: category.categoryId,
          network,
          signer: harness.proverSigner,
          threadOutRef: init.nextThreadOutRef,
          stateQueueBlockOutRef: setup.fraudulentBlockOutRef,
          txInclusion: prepared.txInclusion,
          publishedProofChunks: publishedProof.chunks,
          referenceScriptUtxo: step01Ref,
          witnessReferenceScripts: harness.witnessReferenceScripts,
        }),
    );
    expect(step01Capture.measurement.completeSignedBytes).toBeLessThan(16_384);

    const step02 = await submitTurns(buildWithdrawnReferenceInputStep02, {
      lucid: harness.proverLucid,
      contracts: family,
      categoryId: category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: step01Capture.result.nextThreadOutRef,
      referenceInputs: prepared.referenceInputs,
      nativeTxCompactCbor: prepared.txInclusion.nativeTxCompactCbor,
      badReferenceInputIndex: BigInt(prepared.badReferenceInputIndex),
      referenceScriptUtxo: step02Ref,
    });

    const planned = planWithdrawnReferenceInputStructuredEvidence(
      prepared.withdrawalMembership,
    );
    expect(planned.publicationDatums.length).toBeGreaterThanOrEqual(2);
    const evidenceReferences = await publishStructuredDatums({
      lucid: harness.proverLucid,
      signer: harness.proverSigner,
      datums: planned.publicationDatums,
    });

    const step03Capture = await captureEmulatorSubmission(
      harness.emulator,
      () =>
        buildAndSubmit(buildWithdrawnReferenceInputStep03, {
          lucid: harness.proverLucid,
          contracts: family,
          categoryId: category.categoryId,
          signer: harness.proverSigner,
          threadOutRef: step02.nextThreadOutRef,
          withdrawalMembership: prepared.withdrawalMembership,
          evidenceReferences,
          referenceScriptUtxo: step03Ref,
          witnessReferenceScripts: harness.witnessReferenceScripts,
        }),
    );
    expect(step03Capture.measurement.completeSignedBytes).toBeLessThan(16_384);
    const fraudProof = await expectSingleUtxoWithUnit(
      harness.proverLucid,
      family.fraudProof.spendingScriptAddress,
      step03Capture.result.fraudProofUnit,
    );
    expect(outRefLabel(fraudProof)).toBe(step03Capture.result.fraudProofOutRef);
    expect(await Effect.runPromise(SDK.hashBlockHeader(header))).toBe(
      setup.headerHash,
    );
  }, 600_000);

  it("accepts InlineEvidence on step-03 and refuses mismatched evidenceReferences fail-closed", async () => {
    const harness = await makeWithdrawnReferenceInputEmulatorHarness();
    const scenario = await setupWithdrawnReferenceInputScenario({ harness });
    const [step01Ref, step02Ref, step03Ref] =
      await publishWithdrawnReferenceInputReferenceScripts({
        lucid: harness.funderLucid,
        contracts: harness.family,
      });
    const init = await buildAndSubmit(buildWithdrawnReferenceInputInit, {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: harness.family,
      category: harness.category,
      catalogue: {
        policyId: harness.contracts.fraudProofCatalogue.policyId,
        spendingScriptAddress:
          harness.contracts.fraudProofCatalogue.spendingScriptAddress,
        root: harness.catalogue.root,
      },
      signer: harness.proverSigner,
      fraudulentBlockOutRef: scenario.setup.fraudulentBlockOutRef,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
    const step01 = await buildAndSubmit(buildWithdrawnReferenceInputStep01, {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      contracts: harness.family,
      categoryId: harness.category.categoryId,
      network,
      signer: harness.proverSigner,
      threadOutRef: init.nextThreadOutRef,
      stateQueueBlockOutRef: scenario.setup.fraudulentBlockOutRef,
      txInclusion: scenario.prepared.txInclusion,
      referenceScriptUtxo: step01Ref,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
    const step02 = await submitTurns(buildWithdrawnReferenceInputStep02, {
      lucid: harness.proverLucid,
      contracts: harness.family,
      categoryId: harness.category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: step01.nextThreadOutRef,
      referenceInputs: scenario.prepared.referenceInputs,
      nativeTxCompactCbor: scenario.prepared.txInclusion.nativeTxCompactCbor,
      badReferenceInputIndex: BigInt(scenario.prepared.badReferenceInputIndex),
      referenceScriptUtxo: step02Ref,
    });

    await expect(
      buildAndSubmit(buildWithdrawnReferenceInputStep03, {
        lucid: harness.proverLucid,
        contracts: harness.family,
        categoryId: harness.category.categoryId,
        signer: harness.proverSigner,
        threadOutRef: step02.nextThreadOutRef,
        withdrawalMembership: scenario.prepared.withdrawalMembership,
        evidenceReferences: [],
        referenceScriptUtxo: step03Ref,
        witnessReferenceScripts: harness.witnessReferenceScripts,
      }),
    ).rejects.toThrow(/do not match/u);

    const step03 = await buildAndSubmit(buildWithdrawnReferenceInputStep03, {
      lucid: harness.proverLucid,
      contracts: harness.family,
      categoryId: harness.category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: step02.nextThreadOutRef,
      withdrawalMembership: scenario.prepared.withdrawalMembership,
      membershipCarriageMode: "inline",
      referenceScriptUtxo: step03Ref,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
    await expectSingleUtxoWithUnit(
      harness.proverLucid,
      harness.family.fraudProof.spendingScriptAddress,
      step03.fraudProofUnit,
    );
  }, 600_000);
});
