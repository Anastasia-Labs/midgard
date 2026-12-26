import {
  encodeMidgardForcedTxCanonical,
  ledgerEd25519SignatureReady,
} from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import {
  decodeMissingSignatureStep02Datum,
  decodeMissingSignatureStep04Datum,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data, getAddressDetails } from "@lucid-evolution/lucid";
import { beforeAll, describe, expect, it } from "vitest";

import type { CanonicalBlockEvidence } from "../src/evidence/canonical-block-evidence.js";
import {
  detectMissingSignatureForcedAccepted,
  prepareMissingSignatureForcedAccepted,
} from "../src/missing-signature/forced-accepted.js";
import { buildMissingSignatureInit } from "../src/missing-signature/submit-missing-signature-init.js";
import { buildMissingSignatureStep01 } from "../src/missing-signature/submit-missing-signature-step-01.js";
import { buildMissingSignatureStep01ForcedAccepted } from "../src/missing-signature/submit-missing-signature-step-01-forced-accepted.js";
import { buildMissingSignatureStep02 } from "../src/missing-signature/submit-missing-signature-step-02.js";
import { buildMissingSignatureStep04 } from "../src/missing-signature/submit-missing-signature-step-04.submit-missing-signature-step04.js";
import { submitRemoveFraudulentBlock } from "../src/remove-fraudulent-block.submit-remove-fraudulent-block.js";
import { parseSubmitStep01TxInclusion } from "../src/step-support.js";
import { buildCountedRoot } from "../src/transition-trace/phas.js";
import { eventKeyFingerprint } from "../src/transition-trace/reconstruct.transition-trace-reconstruction.js";
import { network } from "./support/emulator/blueprints.js";
import {
  alignUnixTimeToEmulatorSlotBoundary,
  expectSingleUtxoWithUnit,
  funderPaymentKeyHash,
  registerChunkedVerifyRewardAccount,
} from "./support/emulator/emulator-context.js";
import { makeHeader } from "./support/emulator/header-fixtures.js";
import { captureEmulatorSubmission } from "./support/emulator/measurement.js";
import { publishRemovalReferenceScripts } from "./support/emulator/reference-scripts.publish-fault-proof-witness-reference-scripts.js";
import { buildRemovalDeploymentInfo } from "./support/emulator/removal-deployment.build-removal-deployment-info.js";
import { submitSetupTx } from "./support/emulator/setup-tx.submit-setup-tx.js";
import {
  makeMissingSignatureEmulatorHarness,
  publishMissingSignatureReferenceScripts,
} from "./support/missing-signature-emulator.build-missing-signature-subject.js";
import { buildMissingSignatureForcedTransaction } from "./support/missing-signature-forced-shapes.js";
import { buildInvalidForcedTransitionTraceFixture } from "./support/submit-init/forced-transitions.js";
import { buildTransactionInclusionFixture } from "./support/submit-init/inclusion.js";
import { countedTransactionsRoot } from "./support/submit-init/transaction-material.js";
import {
  buildAndSubmit,
  publishProofChunks,
  submitTurns,
} from "./support/submit-steps.js";
import { syntheticDeepMembershipProof } from "./support/synthetic-deep-proof.js";

beforeAll(() => ledgerEd25519SignatureReady());

describe("missing-signature Wave-2 off-chain parity", () => {
  it("executes depth-64 PublishedChunkInclusion on step-01 Arm 1 within L1 envelope", async () => {
    const harness = await makeMissingSignatureEmulatorHarness();
    const baseFixture = await buildTransactionInclusionFixture();
    const baseInclusion = baseFixture.tx1.inclusion as {
      readonly nativeTxId: string;
      readonly nativeTx: SDK.NativeTxCompact;
      readonly nativeTxCompactCbor: string;
      readonly l2TransactionSourceCbor: string;
      readonly transactionsPhasRoot: string;
      readonly txMembershipProofCbor: string;
    };
    const deep = syntheticDeepMembershipProof({
      key: Buffer.from(baseInclusion.nativeTxId, "hex"),
      value: Buffer.from(baseInclusion.l2TransactionSourceCbor, "hex"),
      branchLevels: 64,
    });
    const startTime =
      alignUnixTimeToEmulatorSlotBoundary(
        harness.funderLucid,
        harness.emulator.now() + 120_000,
      ) - 1;
    const header = makeHeader(
      await funderPaymentKeyHash(harness.funderLucid),
      startTime,
      await countedTransactionsRoot(deep.transactionsPhasRoot, 1n),
      1n,
    );
    const setup = await submitSetupTx({
      lucid: harness.funderLucid,
      contracts: harness.contracts,
      nonceUtxo: harness.nonceUtxo,
      catalogue: harness.catalogue,
      header,
    });
    await registerChunkedVerifyRewardAccount(
      harness.funderLucid,
      harness.realBlueprint,
    );
    const [step01] = await publishMissingSignatureReferenceScripts({
      lucid: harness.funderLucid,
      contracts: harness.missingSignature,
    });
    const initialized = await buildAndSubmit(buildMissingSignatureInit, {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: harness.missingSignature,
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
    const published = await publishProofChunks({
      lucid: harness.proverLucid,
      signer: harness.proverSigner,
      proofCbor: deep.proofCbor,
    });
    expect(published.chunks).toHaveLength(4);
    const capture = await captureEmulatorSubmission(harness.emulator, () =>
      buildAndSubmit(buildMissingSignatureStep01, {
        lucid: harness.proverLucid,
        blueprint: harness.realBlueprint,
        network,
        contracts: harness.missingSignature,
        categoryId: harness.category.categoryId,
        signer: harness.proverSigner,
        threadOutRef: initialized.nextThreadOutRef,
        stateQueueBlockOutRef: setup.fraudulentBlockOutRef,
        txInclusion: parseSubmitStep01TxInclusion({
          ...baseInclusion,
          transactionsPhasRoot: deep.transactionsPhasRoot,
          txMembershipProofCbor: deep.proofCbor,
        }),
        publishedProofChunks: published.chunks,
        referenceScriptUtxo: step01,
        witnessReferenceScripts: harness.witnessReferenceScripts,
      }),
    );
    expect(capture.measurement.completeSignedBytes).toBeLessThanOrEqual(15_872);
    expect(capture.measurement.executionMemory).toBeLessThanOrEqual(
      13_200_000n,
    );
    expect(capture.measurement.executionSteps).toBeLessThanOrEqual(
      8_000_000_000n,
    );
    const [txHash, outIdx] = capture.result.nextThreadOutRef.split("#");
    const [step02Utxo] = await harness.proverLucid.utxosByOutRef([
      { txHash: txHash!, outputIndex: Number(outIdx) },
    ]);
    expect(decodeMissingSignatureStep02Datum(step02Utxo!.datum!).data).toEqual({
      verified_tx_id: baseInclusion.nativeTxId,
      verified_witness_set_hash: capture.result.verifiedWitnessSetHash,
      source_kind: 0n,
    });
  }, 300_000);

  it("convicts a ForcedTxValid forced tx via step-01 Arm 3 -> step-02 (3-field) -> step-04 (5-field Scan+Finalize) and removes the block", async () => {
    const harness = await makeMissingSignatureEmulatorHarness();
    // 35 address witnesses with forged signature forces a 5-field Scan self-loop
    // (32 items) followed by Finalize (3 items) on step_04.
    const tx = buildMissingSignatureForcedTransaction({
      witnessCount: 35,
      signerCount: 1,
      forged: true,
    });
    const credential = getAddressDetails(
      await harness.funderLucid.wallet().address(),
    ).paymentCredential!;
    const base = await buildInvalidForcedTransitionTraceFixture({
      operatorVkey: credential.hash,
      now:
        alignUnixTimeToEmulatorSlotBoundary(
          harness.funderLucid,
          harness.emulator.now() + 120_000,
        ) - 1,
    });
    const key = base.eventKey.ForcedTransactionEventKey.tx_order_id;
    const value: SDK.ForcedInclusionTxV1 = {
      tx_id: tx.transactionId,
      submitted_source: tx.source,
      verdict: "ForcedTxValid",
    };
    const keyBytes = Buffer.from(Data.to(key, SDK.OutputReference), "hex");
    const valueBytes = Buffer.from(
      Data.to(value as never, SDK.ForcedInclusionTxV1Schema as never),
      "hex",
    );
    const root = await buildCountedRoot(SDK.ROOT_DOMAINS.forcedTransactionsV1, [
      { key: keyBytes, value: valueBytes },
    ]);
    const setup = await submitSetupTx({
      lucid: harness.funderLucid,
      contracts: harness.contracts,
      nonceUtxo: harness.nonceUtxo,
      catalogue: harness.catalogue,
      header: {
        ...base.header,
        forcedTransactionsRoot: root.root,
        forcedTransactionCount: root.count,
      },
    });
    const entry = {
      key,
      value,
      keyBytes,
      valueBytes,
      fullTransactionCbor: encodeMidgardForcedTxCanonical(tx.transaction),
    };
    const eventKey = { ForcedTransactionEventKey: { tx_order_id: key } };
    const fingerprint = eventKeyFingerprint(eventKey);
    const block = {
      headerHash: setup.headerHash,
      header: setup.header,
      transactions: [],
      reconstruction: {
        forcedTransactions: [entry],
        rootData: { forcedTransactions: root },
        sourceEventsByFingerprint: new Map([
          [
            fingerprint,
            { phase: "ForcedTransaction", eventKey, fingerprint, entry },
          ],
        ]),
      },
    } as unknown as CanonicalBlockEvidence;

    const prepared = await prepareMissingSignatureForcedAccepted({ block });
    expect(prepared.evidence.subject.direction).toBe(0n);
    expect(prepared.evidence.subject.source_kind).toBe(1n);
    expect(prepared.evidence.accusedRequiredSignerIndex).toBe(0n);

    // Honest ForcedTxValid (validly signed) produces zero detections.
    const honest = buildMissingSignatureForcedTransaction({
      witnessCount: 2,
      signerCount: 1,
      forged: false,
    });
    expect(
      detectMissingSignatureForcedAccepted({
        block: {
          ...block,
          reconstruction: {
            ...block.reconstruction,
            forcedTransactions: [
              {
                key,
                value: {
                  tx_id: honest.transactionId,
                  submitted_source: honest.source,
                  verdict: "ForcedTxValid",
                },
                fullTransactionCbor: encodeMidgardForcedTxCanonical(
                  honest.transaction,
                ),
              },
            ],
          },
        } as unknown as CanonicalBlockEvidence,
      }),
    ).toHaveLength(0);

    const [step01Ref, step02Ref, step04Ref] =
      await publishMissingSignatureReferenceScripts({
        lucid: harness.funderLucid,
        contracts: harness.missingSignature,
      });
    const init = await buildAndSubmit(buildMissingSignatureInit, {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: harness.missingSignature,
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
    const step01 = await buildAndSubmit(
      buildMissingSignatureStep01ForcedAccepted,
      {
        lucid: harness.proverLucid,
        contracts: harness.missingSignature,
        categoryId: harness.category.categoryId,
        signer: harness.proverSigner,
        threadOutRef: init.nextThreadOutRef,
        verifiedTxId: prepared.transactionId,
        verifiedWitnessSetHash: prepared.verifiedWitnessSetHash,
        forcedSource: prepared.forcedSource,
        referenceScriptUtxo: step01Ref,
      },
    );
    const [s2Hash, s2Idx] = step01.nextThreadOutRef.split("#");
    const [step02Utxo] = await harness.proverLucid.utxosByOutRef([
      { txHash: s2Hash!, outputIndex: Number(s2Idx) },
    ]);
    expect(decodeMissingSignatureStep02Datum(step02Utxo!.datum!).data).toEqual({
      verified_tx_id: prepared.transactionId,
      verified_witness_set_hash: prepared.verifiedWitnessSetHash,
      source_kind: 1n,
    });

    const step02 = await submitTurns(buildMissingSignatureStep02, {
      lucid: harness.proverLucid,
      contracts: harness.missingSignature,
      categoryId: harness.category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: step01.nextThreadOutRef,
      requiredSignerHashes: prepared.evidence.requiredSignerHashes,
      nativeTxCompactCbor: prepared.nativeTxCompactCbor,
      badRequiredSignerHashIndex: prepared.evidence.accusedRequiredSignerIndex,
      referenceScriptUtxo: step02Ref,
    });
    const [s4Hash, s4Idx] = step02.nextThreadOutRef.split("#");
    const [step04EntryUtxo] = await harness.proverLucid.utxosByOutRef([
      { txHash: s4Hash!, outputIndex: Number(s4Idx) },
    ]);
    expect(
      decodeMissingSignatureStep04Datum(step04EntryUtxo!.datum!).data,
    ).toEqual({
      missing_required_signer_hash: prepared.evidence.accusedRequiredSignerHash,
      verified_tx_id: prepared.transactionId,
      verified_witness_set_hash: prepared.verifiedWitnessSetHash,
      field_walk_checkpoint_hash: "",
      source_kind: 1n,
    });

    const scan = await submitTurns(buildMissingSignatureStep04, {
      lucid: harness.proverLucid,
      contracts: harness.missingSignature,
      categoryId: harness.category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: step02.nextThreadOutRef,
      addrTxWits: prepared.evidence.addrTxWits,
      nativeTxCompactCbor: prepared.nativeTxCompactCbor,
      witnessSetCompact: prepared.witnessSetCompact,
      referenceScriptUtxo: step04Ref,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
    expect(scan.kind).toBe("advanced");
    if (scan.kind !== "advanced") throw new Error("expected Scan step");
    const [scanHash, scanIdx] = scan.nextThreadOutRef.split("#");
    const [step04MidUtxo] = await harness.proverLucid.utxosByOutRef([
      { txHash: scanHash!, outputIndex: Number(scanIdx) },
    ]);
    expect(
      decodeMissingSignatureStep04Datum(step04MidUtxo!.datum!).data
        ?.source_kind,
    ).toBe(1n);

    const proven = await submitTurns(buildMissingSignatureStep04, {
      lucid: harness.proverLucid,
      contracts: harness.missingSignature,
      categoryId: harness.category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: scan.nextThreadOutRef,
      addrTxWits: prepared.evidence.addrTxWits,
      nativeTxCompactCbor: prepared.nativeTxCompactCbor,
      witnessSetCompact: prepared.witnessSetCompact,
      referenceScriptUtxo: step04Ref,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
    expect(proven.kind).toBe("proven");
    if (proven.kind !== "proven") throw new Error("expected Finalize step");
    await expectSingleUtxoWithUnit(
      harness.proverLucid,
      harness.missingSignature.fraudProof.spendingScriptAddress,
      proven.fraudProofUnit,
    );

    const removalRefs = await publishRemovalReferenceScripts({
      lucid: harness.proverLucid,
      contracts: harness.contracts,
    });
    const now = BigInt(harness.emulator.now());
    await submitRemoveFraudulentBlock({
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      deploymentInfo: buildRemovalDeploymentInfo(
        harness.contracts,
        harness.catalogue,
        { removalReferenceScripts: removalRefs.published },
      ),
      network,
      signer: harness.proverSigner,
      fraudCategory: "missingSignature",
      fraudulentHeaderHash: setup.headerHash,
      requireReferenceScripts: true,
      validFrom: now > 120_000n ? now - 120_000n : 0n,
      validTo: now + 300_000n,
    });
    await expect(
      harness.proverLucid.utxosAtWithUnit(
        harness.contracts.stateQueue.spendingScriptAddress,
        setup.stateQueueBlockUnit,
      ),
    ).resolves.toHaveLength(0);
  }, 300_000);
});
