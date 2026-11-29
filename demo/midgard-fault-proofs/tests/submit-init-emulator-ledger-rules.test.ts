import {
  encodeCbor,
  encodeMidgardNativeTxCanonical,
  encodeMidgardSpendInputItem,
  materializeMidgardNativeTxFromCanonical,
} from "@al-ft/midgard-core";
/**
 * Ledger-rule fraud-proof journeys: invalid validity range and non-existent
 * input.
 *
 * Split out of `submit-init-emulator.test.ts`. The split was made while
 * `@lucid-evolution/uplc` (through 0.2.22) leaked wasm linear memory on every
 * script evaluation and vitest isolates per FILE; that leak is fixed upstream,
 * and the split is kept so each file runs in its own fresh process.
 */
import { outRefLabel } from "@al-ft/midgard-core";
import {
  acceptedVerdictSubject,
  FraudProofTokenDatum,
  InvalidRangeStep02Datum,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data, getAddressDetails, toUnit } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import type { InvalidRangeContracts } from "../src/invalid-range/contracts.js";
import { buildInvalidRangeStep02V1 } from "../src/invalid-range/submit.js";
import { submitRemoveFraudulentBlock } from "../src/remove-fraudulent-block.submit-remove-fraudulent-block.js";
import {
  inputExistenceExecutionContext,
  publishInputExistenceSelectionCarriage,
  requireInputExistenceTerminalResult,
} from "./support/input-existence-execution-context.js";
import {
  buildInvalidRangeTransactionInclusionFixture,
  buildNonExistentInputFixture,
  countedTransactionsRoot,
  expectStateQueueHeaderOrder,
  registerPexcludesExclusionRewardAccount,
} from "./support/submit-init-emulator-fixtures.js";
import {
  alignUnixTimeToEmulatorSlotBoundary,
  buildRemovalDeploymentInfo,
  captureEmulatorSubmission,
  commitSlotForBlockTime,
  type CompleteSignedTransactionMeasurement,
  expectProofFit,
  expectSingleUtxoWithUnit,
  funderPaymentKeyHash,
  makeFaultProofEmulatorHarness,
  makeHeader,
  network,
  publishRemovalReferenceScripts,
  submitSetupTx,
} from "./support/submit-init-emulator-shared.js";
import {
  parseSubmitStep01TxInclusion,
  submitInvalidRangeStep01,
  submitNonExistentInputStep01,
  submitNonExistentInputStep02,
  submitNonExistentInputStep03,
  submitNonExistentInputStep04,
} from "./support/submit-steps.diagnostic.js";
import { submitInit } from "./support/submit-steps.init.js";
import { buildAndSubmit } from "./support/submit-steps.js";

describe("fault-proof emulator integration", () => {
  it("proves and removes a tail invalid-range block end to end", async () => {
    const harness = await makeFaultProofEmulatorHarness({
      contractOptions: {
        realInvalidRange: true,
        alwaysFraudProofCatalogue: true,
      },
    });
    const {
      realBlueprint,
      emulator,
      funderLucid,
      proverLucid,
      proverSigner,
      nonceUtxo,
      contracts,
      catalogue,
    } = harness;
    // See `publishRemovalReferenceScripts`: removal must source these seven
    // validators from reference inputs to stay inside the 16,384-byte L1
    // envelope. Published before the header clock is sampled so the whole
    // timeline shifts uniformly.
    const removalReferenceScriptPublications =
      await publishRemovalReferenceScripts({
        lucid: proverLucid,
        contracts,
      });
    const headerStartTime =
      alignUnixTimeToEmulatorSlotBoundary(
        funderLucid,
        emulator.now() + 120_000,
      ) - 1;
    const invalidRangeInclusion =
      await buildInvalidRangeTransactionInclusionFixture({
        blockSlot: commitSlotForBlockTime(
          contracts.l1SlotConfig,
          BigInt(headerStartTime + 1_000),
        ),
      });
    expect(invalidRangeInclusion.violationReason).toBe(
      "starts-after-block-slot",
    );

    const funderKeyHash = await funderPaymentKeyHash(funderLucid);
    const requestedFraudulentHeader = makeHeader(
      funderKeyHash,
      headerStartTime,
      await countedTransactionsRoot(
        invalidRangeInclusion.transactionsRoot,
        invalidRangeInclusion.l2TransactionCount,
      ),
      invalidRangeInclusion.l2TransactionCount,
    );
    const setup = await submitSetupTx({
      lucid: funderLucid,
      contracts,
      nonceUtxo,
      catalogue,
      header: requestedFraudulentHeader,
    });
    const fraudulentHeader = setup.header;
    const { headerHash } = setup;
    await expectStateQueueHeaderOrder({
      lucid: funderLucid,
      contracts,
      expectedHeaderHashes: [headerHash],
    });

    const deploymentInfo = buildRemovalDeploymentInfo(contracts, catalogue, {
      removalReferenceScripts: removalReferenceScriptPublications.published,
    });
    const proofFit: Record<string, CompleteSignedTransactionMeasurement> = {};
    const { maxTxExMem, maxTxExSteps } = emulator.protocolParameters;
    const initResultCapture = await captureEmulatorSubmission(
      emulator,
      async () =>
        submitInit({
          lucid: proverLucid,
          witnessReferenceScripts: harness.witnessReferenceScripts,
          blueprint: realBlueprint,
          deploymentInfo,
          network,
          signer: proverSigner,
          fraudCategory: "invalidRange",
          fraudulentBlockOutRef: setup.fraudulentBlockOutRef,
          awaitConfirmation: true,
        }),
    );
    const initResult = initResultCapture.result;
    proofFit["init"] = initResultCapture.measurement;

    expect(initResult.txHash).toHaveLength(64);
    expect(initResult.fraudulentHeaderHash).toBe(headerHash);
    expect(initResult.fraudCategoryName).toBe("invalidRange");
    expect(initResult.fraudCategoryId).toBe(
      catalogue.categories.invalidRange.categoryId,
    );
    expect(initResult.computationThreadAssetName).toBe(
      `${catalogue.categories.invalidRange.categoryId}${headerHash}`,
    );

    const firstStepUtxo = await expectSingleUtxoWithUnit(
      proverLucid,
      initResult.firstStepAddress,
      initResult.computationThreadUnit,
    );
    const proverPaymentCredential = getAddressDetails(
      await proverLucid.wallet().address(),
    ).paymentCredential;
    expect(proverPaymentCredential?.type).toBe("Key");
    const proverPaymentKeyHash = proverPaymentCredential!.hash;

    const step01ResultCapture = await captureEmulatorSubmission(
      emulator,
      async () =>
        submitInvalidRangeStep01({
          lucid: proverLucid,
          referenceScriptUtxo:
            harness.faultProofReferenceScripts.fraudProofInvalidRange!.utxo,
          witnessReferenceScripts: harness.witnessReferenceScripts,
          blueprint: realBlueprint,
          deploymentInfo,
          network,
          signer: proverSigner,
          threadOutRef: outRefLabel(firstStepUtxo),
          stateQueueBlockOutRef: setup.fraudulentBlockOutRef,
          txInclusion: parseSubmitStep01TxInclusion(
            invalidRangeInclusion.badTx.inclusion,
          ),
          awaitConfirmation: true,
        }),
    );
    const step01Result = step01ResultCapture.result;
    proofFit["step-01"] = step01ResultCapture.measurement;

    expect(step01Result.txHash).toHaveLength(64);
    expect(step01Result.fraudulentHeaderHash).toBe(headerHash);
    expect(step01Result.nativeTxId).toBe(
      invalidRangeInclusion.badTx.nativeTxId,
    );
    expect(step01Result.blockSlot).toBe(fraudulentHeader.blockSlot);
    expect(step01Result.normalizedValidityRange).toEqual(
      invalidRangeInclusion.normalizedValidityRange,
    );
    expect(step01Result.violationReason).toBe("starts-after-block-slot");
    await expect(
      proverLucid.utxosAtWithUnit(
        initResult.firstStepAddress,
        initResult.computationThreadUnit,
      ),
    ).resolves.toHaveLength(0);

    const secondStepUtxo = await expectSingleUtxoWithUnit(
      proverLucid,
      step01Result.secondStepAddress,
      initResult.computationThreadUnit,
    );
    const step02Datum = Data.from(
      secondStepUtxo.datum!,
      InvalidRangeStep02Datum,
    );
    expect(step02Datum).toEqual({
      fraud_prover: proverPaymentKeyHash,
      data: {
        subject: acceptedVerdictSubject(invalidRangeInclusion.badTx.nativeTxId),
        block_slot: fraudulentHeader.blockSlot,
        bad_tx_normalized_validity_range:
          invalidRangeInclusion.normalizedValidityRange,
      },
    });

    const references = [
      harness.faultProofReferenceScripts.fraudProofInvalidRange!.utxo,
      harness.faultProofReferenceScripts.fraudProofInvalidRangeStep02!.utxo,
    ] as const;
    const invalidRangeContracts: InvalidRangeContracts = {
      steps: contracts.fraudProofContracts.invalidRange.steps.map(
        (step, index) => ({
          ...step,
          blueprintTitle: `fraud_proofs/invalid_range/step_0${index + 1}.main.spend`,
          referenceOutRef: outRefLabel(references[index]!),
        }),
      ) as unknown as InvalidRangeContracts["steps"],
      computationThread: contracts.computationThread,
      fraudProof: contracts.fraudProof,
      hubOraclePolicyId: contracts.hubOracle.policyId,
      stateQueuePolicyId: contracts.stateQueue.policyId,
    };
    const step02ResultCapture = await captureEmulatorSubmission(
      emulator,
      async () =>
        buildAndSubmit(buildInvalidRangeStep02V1, {
          lucid: proverLucid,
          contracts: invalidRangeContracts,
          categoryId: catalogue.categories.invalidRange.categoryId,
          signer: proverSigner,
          threadOutRef: outRefLabel(secondStepUtxo),
          evidence: {
            subject: acceptedVerdictSubject(
              invalidRangeInclusion.badTx.nativeTxId,
            ),
            blockSlot: fraudulentHeader.blockSlot,
            normalizedRange: invalidRangeInclusion.normalizedValidityRange,
          },
          referenceScriptUtxo: references[1],
          witnessReferenceScripts: harness.witnessReferenceScripts,
        }),
    );
    const step02Result = step02ResultCapture.result;
    proofFit["step-02"] = step02ResultCapture.measurement;

    expect(step02Result.txHash).toHaveLength(64);
    expect(step02Result.fraudulentHeaderHash).toBe(headerHash);
    expect(step02Result.fraudProofAssetName).toBe(
      initResult.computationThreadAssetName,
    );
    expect(step02Result.fraudProofUnit).toBe(
      toUnit(
        contracts.fraudProof.policyId,
        initResult.computationThreadAssetName,
      ),
    );
    await expect(
      proverLucid.utxosAtWithUnit(
        step01Result.secondStepAddress,
        initResult.computationThreadUnit,
      ),
    ).resolves.toHaveLength(0);

    const fraudProofUtxo = await expectSingleUtxoWithUnit(
      proverLucid,
      contracts.fraudProof.spendingScriptAddress,
      step02Result.fraudProofUnit,
    );
    expect(Data.from(fraudProofUtxo.datum!, FraudProofTokenDatum)).toEqual({
      fraud_prover: proverPaymentKeyHash,
    });

    const removeNow = BigInt(emulator.now());
    const removeResultCapture = await captureEmulatorSubmission(
      emulator,
      async () =>
        submitRemoveFraudulentBlock({
          lucid: proverLucid,
          blueprint: realBlueprint,
          deploymentInfo,
          network,
          signer: proverSigner,
          fraudCategory: "invalidRange",
          fraudulentHeaderHash: headerHash,
          awaitConfirmation: true,
          requireReferenceScripts: true,
          validFrom: removeNow > 120_000n ? removeNow - 120_000n : 0n,
          validTo: removeNow + 300_000n,
        }),
    );
    const removeResult = removeResultCapture.result;
    proofFit["remove"] = removeResultCapture.measurement;

    expect(removeResult.fraudCategory).toBe("invalidRange");
    expect(removeResult.fraudCategoryId).toBe(
      catalogue.categories.invalidRange.categoryId,
    );
    expect(removeResult.stateQueueMutationLease).toBeNull();
    expect(removeResult.transactions.map((tx) => tx.kind)).toEqual([
      "remove-target",
    ]);
    expect(removeResult.transactions.map((tx) => tx.removedHeaderHash)).toEqual(
      [headerHash],
    );
    expect(removeResult.transactions.map((tx) => tx.slashingApproach)).toEqual([
      "SlashActiveOperator",
    ]);
    await expectStateQueueHeaderOrder({
      lucid: funderLucid,
      contracts,
      expectedHeaderHashes: [],
    });
    await expect(
      funderLucid.utxosAtWithUnit(
        contracts.stateQueue.spendingScriptAddress,
        setup.stateQueueBlockUnit,
      ),
    ).resolves.toHaveLength(0);
    await expect(
      funderLucid.utxosAtWithUnit(
        contracts.activeOperators.spendingScriptAddress,
        setup.activeOperatorNodeUnit,
      ),
    ).resolves.toHaveLength(0);
    const retainedFraudProof = await expectSingleUtxoWithUnit(
      proverLucid,
      contracts.fraudProof.spendingScriptAddress,
      step02Result.fraudProofUnit,
    );
    expect(outRefLabel(retainedFraudProof)).toBe(outRefLabel(fraudProofUtxo));
    expect(retainedFraudProof.assets[step02Result.fraudProofUnit]).toBe(1n);

    // invalid-range proof fit. Every transaction of the complete
    // correction path is measured, not just the largest one.
    expect(Object.keys(proofFit)).toEqual([
      "init",
      "step-01",
      "step-02",
      "remove",
    ]);
    for (const [stage, measurement] of Object.entries(proofFit)) {
      expectProofFit({
        stage: `invalid-range ${stage}`,
        measurement,
        maxTxExMem,
        maxTxExSteps,
      });
    }
    if (process.env["MIDGARD_PRINT_PROOF_FIT"] === "1") {
      console.log(
        `invalid-range proof fit: ${JSON.stringify(
          Object.fromEntries(
            Object.entries(proofFit).map(([stage, measurement]) => [
              stage,
              {
                bytes: measurement.completeSignedBytes,
                l1ByteMargin: measurement.l1ByteMargin,
                memory: measurement.executionMemory.toString(),
                steps: measurement.executionSteps.toString(),
              },
            ]),
          ),
          null,
          2,
        )}`,
      );
    }
  }, 180_000);

  it("proves and removes a tail non-existent-input block end to end", async () => {
    const harness = await makeFaultProofEmulatorHarness({
      contractOptions: {
        realNonExistentInput: true,
        alwaysFraudProofCatalogue: true,
      },
      registerAdditionalRewardAccounts: registerPexcludesExclusionRewardAccount,
    });
    const {
      realBlueprint,
      emulator,
      funderLucid,
      proverLucid,
      proverSigner,
      contracts,
      catalogue,
    } = harness;
    const fixture = await buildNonExistentInputFixture();
    const context = await inputExistenceExecutionContext({
      harness,
      nativeTx: fixture.nativeTx,
      field: 0,
      inputIndex: fixture.badInputIndex,
    });
    const { setup } = context;
    const { headerHash } = setup;
    const removalReferenceScriptPublications =
      await publishRemovalReferenceScripts({ lucid: proverLucid, contracts });
    const deploymentInfo = buildRemovalDeploymentInfo(contracts, catalogue, {
      removalReferenceScripts: removalReferenceScriptPublications.published,
    });
    const stageArguments = { ...context.arguments, deploymentInfo };
    const proofFit: Record<string, CompleteSignedTransactionMeasurement> = {};
    const { maxTxExMem, maxTxExSteps } = emulator.protocolParameters;
    const initResultCapture = await captureEmulatorSubmission(
      emulator,
      async () =>
        submitInit({
          lucid: proverLucid,
          witnessReferenceScripts: harness.witnessReferenceScripts,
          blueprint: realBlueprint,
          deploymentInfo,
          network,
          signer: proverSigner,
          fraudCategory: "nonExistentInput",
          fraudulentBlockOutRef: setup.fraudulentBlockOutRef,
          awaitConfirmation: true,
        }),
    );
    const initResult = initResultCapture.result;
    proofFit["init"] = initResultCapture.measurement;
    expect(initResult.fraudCategoryName).toBe("nonExistentInput");
    expect(initResult.computationThreadAssetName).toBe(
      `${catalogue.categories.nonExistentInput.categoryId}${headerHash}`,
    );

    const firstStepUtxo = await expectSingleUtxoWithUnit(
      proverLucid,
      initResult.firstStepAddress,
      initResult.computationThreadUnit,
    );
    const step01ResultCapture = await captureEmulatorSubmission(
      emulator,
      async () =>
        submitNonExistentInputStep01({
          ...stageArguments,
          threadOutRef: outRefLabel(firstStepUtxo),
        }),
    );
    const step01Result = step01ResultCapture.result;
    proofFit["step-01"] = step01ResultCapture.measurement;
    expect(step01Result.sourceEventKey).toEqual(
      context.prepared.source.eventKey,
    );

    const secondStepUtxo = await expectSingleUtxoWithUnit(
      proverLucid,
      contracts.fraudProofContracts.nonExistentInput.steps[1]!
        .spendingScriptAddress,
      initResult.computationThreadUnit,
    );
    // A changed full source cannot reopen under the committed compact/root.
    const tamperedSource = {
      ...context.prepared.source,
      fullTransactionCbor: encodeMidgardNativeTxCanonical(
        materializeMidgardNativeTxFromCanonical({
          ...fixture.nativeTx,
          body: {
            ...fixture.nativeTx.body,
            spendInputsPreimageCbor: encodeCbor(
              fixture.inputsPreimage.map((entry) =>
                encodeMidgardSpendInputItem({
                  txId: Buffer.from(entry.txId, "hex"),
                  outputIndex: Number(entry.index) + 1,
                }),
              ),
            ),
          },
        }),
      ).toString("hex"),
    };
    await expect(
      submitNonExistentInputStep02({
        ...stageArguments,
        prepared: { ...context.prepared, source: tamperedSource },
        threadOutRef: outRefLabel(secondStepUtxo),
      }),
    ).rejects.toThrow(/normal source changed/);
    // The refusal cost the thread nothing: it is still at step 02, unspent.
    await expect(
      proverLucid.utxosAtWithUnit(
        contracts.fraudProofContracts.nonExistentInput.steps[1]!
          .spendingScriptAddress,
        initResult.computationThreadUnit,
      ),
    ).resolves.toHaveLength(1);

    const selectionCarriage = await publishInputExistenceSelectionCarriage(
      harness,
      context.prepared,
    );
    const step02ResultCapture = await captureEmulatorSubmission(
      emulator,
      async () =>
        submitNonExistentInputStep02({
          ...stageArguments,
          ...selectionCarriage,
          threadOutRef: outRefLabel(secondStepUtxo),
        }),
    );
    const step02Result = step02ResultCapture.result;
    proofFit["step-02"] = step02ResultCapture.measurement;
    expect(step02Result.selectedInput?.tx_id).toBe(fixture.missingInputTxId);

    const thirdStepUtxo = await expectSingleUtxoWithUnit(
      proverLucid,
      contracts.fraudProofContracts.nonExistentInput.steps[2]!
        .spendingScriptAddress,
      initResult.computationThreadUnit,
    );
    const step03ResultCapture = await captureEmulatorSubmission(
      emulator,
      async () =>
        submitNonExistentInputStep03({
          ...stageArguments,
          threadOutRef: outRefLabel(thirdStepUtxo),
        }),
    );
    const step03Result = step03ResultCapture.result;
    proofFit["step-03"] = step03ResultCapture.measurement;
    expect(step03Result.selectedInput?.tx_id).toBe(fixture.missingInputTxId);

    const fourthStepUtxo = await expectSingleUtxoWithUnit(
      proverLucid,
      contracts.fraudProofContracts.nonExistentInput.steps[3]!
        .spendingScriptAddress,
      initResult.computationThreadUnit,
    );
    const step04ResultCapture = await captureEmulatorSubmission(
      emulator,
      async () =>
        submitNonExistentInputStep04({
          ...stageArguments,
          threadOutRef: outRefLabel(fourthStepUtxo),
        }),
    );
    const step04Result = requireInputExistenceTerminalResult(
      step04ResultCapture.result,
    );
    proofFit["step-04"] = step04ResultCapture.measurement;
    expect(step04Result.fraudProofUnit).toBe(
      toUnit(
        contracts.fraudProof.policyId,
        initResult.computationThreadAssetName,
      ),
    );

    const proverPaymentKeyHash = getAddressDetails(
      await proverLucid.wallet().address(),
    ).paymentCredential!.hash;
    const fraudProofUtxo = await expectSingleUtxoWithUnit(
      proverLucid,
      contracts.fraudProof.spendingScriptAddress,
      step04Result.fraudProofUnit,
    );
    expect(Data.from(fraudProofUtxo.datum!, FraudProofTokenDatum)).toEqual({
      fraud_prover: proverPaymentKeyHash,
    });

    const removeNow = BigInt(emulator.now());
    const removeResultCapture = await captureEmulatorSubmission(
      emulator,
      async () =>
        submitRemoveFraudulentBlock({
          lucid: proverLucid,
          blueprint: realBlueprint,
          deploymentInfo,
          network,
          signer: proverSigner,
          fraudCategory: "nonExistentInput",
          fraudulentHeaderHash: headerHash,
          awaitConfirmation: true,
          requireReferenceScripts: true,
          validFrom: removeNow > 120_000n ? removeNow - 120_000n : 0n,
          validTo: removeNow + 300_000n,
        }),
    );
    const removeResult = removeResultCapture.result;
    proofFit["remove"] = removeResultCapture.measurement;
    expect(removeResult.fraudCategory).toBe("nonExistentInput");
    expect(removeResult.transactions.map((tx) => tx.removedHeaderHash)).toEqual(
      [headerHash],
    );
    await expectStateQueueHeaderOrder({
      lucid: funderLucid,
      contracts,
      expectedHeaderHashes: [],
    });
    const retainedFraudProof = await expectSingleUtxoWithUnit(
      proverLucid,
      contracts.fraudProof.spendingScriptAddress,
      step04Result.fraudProofUnit,
    );
    expect(retainedFraudProof.assets[step04Result.fraudProofUnit]).toBe(1n);

    // non-existent-input proof fit. Every transaction of the complete
    // correction path is measured, not just the largest one.
    expect(Object.keys(proofFit)).toEqual([
      "init",
      "step-01",
      "step-02",
      "step-03",
      "step-04",
      "remove",
    ]);
    for (const [stage, measurement] of Object.entries(proofFit)) {
      expectProofFit({
        stage: `non-existent-input ${stage}`,
        measurement,
        maxTxExMem,
        maxTxExSteps,
      });
    }
    if (process.env["MIDGARD_PRINT_PROOF_FIT"] === "1") {
      console.log(
        `non-existent-input proof fit: ${JSON.stringify(
          Object.fromEntries(
            Object.entries(proofFit).map(([stage, measurement]) => [
              stage,
              {
                bytes: measurement.completeSignedBytes,
                l1ByteMargin: measurement.l1ByteMargin,
                memory: measurement.executionMemory.toString(),
                steps: measurement.executionSteps.toString(),
              },
            ]),
          ),
          null,
          2,
        )}`,
      );
    }
  }, 180_000);
});
