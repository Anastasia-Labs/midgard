import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { materializeMidgardForcedTxFromCanonical } from "@al-ft/midgard-core/codec/forced";
import * as SDK from "@al-ft/midgard-sdk/core";
import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
  PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE,
} from "@al-ft/midgard-sdk/fraud-proof";
import { describe, expect, it } from "vitest";

import { buildCommittedFieldShapeInit } from "../src/committed-field-shape/submit-committed-field-shape-init.js";
import { canonicalBlockEvidenceFromVerifiedPayload } from "../src/evidence/canonical-block-evidence.js";
import { requireLinearFaultThreadUtxo } from "../src/linear-fault-family.js";
import { deriveProtectedOutputSignerMissingAuthenticatedSource } from "../src/protected-output-signer-missing/authenticated-workflow.derive-protected-output-signer-missing-authenticated-source.js";
import { detectProtectedOutputSignerMissingCompleteReplay } from "../src/protected-output-signer-missing/protected-output-signer-missing.js";
import { buildProtectedOutputSignerMissingStep01Accepted } from "../src/protected-output-signer-missing/submit-step-01-accepted.js";
import { buildProtectedOutputSignerMissingStep01Forced } from "../src/protected-output-signer-missing/submit-step-01-forced.js";
import { buildProtectedOutputSignerMissingStep02 } from "../src/protected-output-signer-missing/submit-step-02.js";
import {
  buildSignerWitnessScan,
  buildSignerWitnessTerminal,
} from "../src/signer-witness-scan/index.js";
import { buildForcedTransactionLeafMembershipProof } from "../src/transition-trace/witnesses.build-source-membership-proof.js";
import { authenticatedHeaderObservation } from "./helpers/canonical-block-evidence-fixture.js";
import {
  compactHex,
  decoyWitness,
  evidenceFor,
  FORCED_ORDER_KEY,
  nativeTxWith,
  publishFamilyReferences,
  registeredContracts,
  validWitness,
  witnessSetCompactHex,
} from "./protected-output-signer-missing-lifecycle.registered-contracts.js";
import { network } from "./support/emulator/blueprints.js";
import {
  alignUnixTimeToEmulatorSlotBoundary,
  funderPaymentKeyHash,
  registerChunkedVerifyRewardAccount,
} from "./support/emulator/emulator-context.js";
import { makeFaultProofEmulatorHarness } from "./support/emulator/harness.js";
import { makeNativeTx } from "./support/emulator/native-tx.js";
import { submitSetupTx } from "./support/emulator/setup-tx.submit-setup-tx.js";
import { buildDecodingBlockFixture } from "./support/native-script-decoding-emulator.build-decoding-block-fixture.js";
import {
  buildAndSubmit,
  publishProofChunks,
  submitTurns,
} from "./support/submit-steps.js";

const toCanonicalEvidence = async (
  block: Awaited<ReturnType<typeof buildDecodingBlockFixture>>,
) =>
  await canonicalBlockEvidenceFromVerifiedPayload({
    observation: authenticatedHeaderObservation(block),
    payloadEnvelopeCbor: block.payloadEnvelopeCbor,
    daProvenance: {
      trustClass: "public_or_permissionless_da",
      sourceId: "test/protected-output-wave2",
      grade: "security",
    },
  });

describe("protectedOutputSignerMissing Wave-2 unit & replay tests", () => {
  it("detects unsigned protected output on ForcedTxValid (Dir A) and derives forcedDirection = 0", async () => {
    await ledgerEd25519SignatureReady();
    const unsignedForced = nativeTxWith({
      fee: 17n,
      witnesses: () => [decoyWitness(0)],
    });
    const block = await buildDecodingBlockFixture({
      operatorVkey: "aa".repeat(28),
      startTime: 1_000_000n,
      priorLedgerRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      subject: {
        kind: "forced",
        nativeTx: unsignedForced,
        orderKey: FORCED_ORDER_KEY,
        verdict: "ForcedTxValid",
      },
    });
    const canonical = await toCanonicalEvidence(block);
    const detections =
      detectProtectedOutputSignerMissingCompleteReplay(canonical);
    expect(detections).toHaveLength(1);
    const finding = detections[0]!;
    expect(finding.subject.source_kind).toBe(1n);
    expect(finding.subject.direction).toBe(
      PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE,
    );
    expect(finding.subject.rejection_reason).toBeNull();
    expect(finding.route).toBe("witness_scan");
    expect(finding.signerPresent).toBe(false);

    const source = await deriveProtectedOutputSignerMissingAuthenticatedSource({
      block: canonical,
      evidence: finding,
    });
    expect(source.forcedDirection).toBe(
      PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE,
    );
    expect(source.forcedMembership).toBeDefined();

    // Signed ForcedTxValid must produce zero detections.
    const signedForced = nativeTxWith({
      fee: 19n,
      witnesses: (txId) => [validWitness(txId)],
    });
    const honestBlock = await buildDecodingBlockFixture({
      operatorVkey: "aa".repeat(28),
      startTime: 1_000_000n,
      priorLedgerRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      subject: {
        kind: "forced",
        nativeTx: signedForced,
        orderKey: FORCED_ORDER_KEY,
        verdict: "ForcedTxValid",
      },
    });
    expect(
      detectProtectedOutputSignerMissingCompleteReplay(
        await toCanonicalEvidence(honestBlock),
      ),
    ).toHaveLength(0);
  });
});

describe("protectedOutputSignerMissing Wave-2 emulator lifecycles", () => {
  it("proves ForcedTxValid Dir A end-to-end through step-01 forced, step-02, scan, and terminal", async () => {
    const harness = await makeFaultProofEmulatorHarness({
      contractOptions: {
        realProtectedOutputSignerMissing: true,
        alwaysFraudProofCatalogue: true,
      },
    });
    const { steps, contracts, category } = await registeredContracts(harness);
    const nativeTx = nativeTxWith({
      fee: 29n,
      witnesses: () => [decoyWitness(0), decoyWitness(1)],
    });
    const block = await buildDecodingBlockFixture({
      operatorVkey: await funderPaymentKeyHash(harness.funderLucid),
      startTime: BigInt(
        alignUnixTimeToEmulatorSlotBoundary(
          harness.funderLucid,
          harness.emulator.now() + 120_000,
        ) - 1,
      ),
      priorLedgerRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      subject: {
        kind: "forced",
        nativeTx,
        orderKey: FORCED_ORDER_KEY,
        verdict: "ForcedTxValid",
      },
    });
    const setup = await submitSetupTx({
      lucid: harness.funderLucid,
      contracts: harness.contracts,
      nonceUtxo: harness.nonceUtxo,
      catalogue: harness.catalogue,
      header: block.header,
    });
    const { refs, certificateRef } = await publishFamilyReferences(
      harness,
      steps,
      "protected-wave2-forced-dir-a",
    );
    const adjudicated = materializeMidgardForcedTxFromCanonical(nativeTx);
    const subject = forcedVerdictSubject({
      transactionId: block.nativeTxId,
      sourceKey: FORCED_ORDER_KEY,
      rejectionReason: null,
    });
    const evidence = evidenceFor(subject, adjudicated);
    expect(evidence.subject.direction).toBe(
      PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE,
    );

    const init = await buildAndSubmit(buildCommittedFieldShapeInit, {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: contracts as never,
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
    const initThreadOutRef = `${init.txHash}#${init.firstStepOutputIndex.toString()}`;
    const membership = await buildForcedTransactionLeafMembershipProof({
      reconstruction: block.reconstruction,
      eventKey: {
        ForcedTransactionEventKey: { tx_order_id: FORCED_ORDER_KEY },
      },
    });
    const step01 = await buildAndSubmit(
      buildProtectedOutputSignerMissingStep01Forced,
      {
        lucid: harness.proverLucid,
        contracts,
        categoryId: category.categoryId,
        signer: harness.proverSigner,
        threadOutRef: initThreadOutRef,
        evidence,
        forcedSource: { header: block.header, membership },
        referenceScriptUtxo: refs[0]!,
      },
    );
    const step02 = await submitTurns(buildProtectedOutputSignerMissingStep02, {
      lucid: harness.proverLucid,
      contracts,
      categoryId: category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: step01.nextThreadOutRef,
      evidence,
      nativeTxCompactCbor: compactHex(adjudicated),
      witnessSetCompactCbor: witnessSetCompactHex(adjudicated),
      referenceScriptUtxo: refs[1]!,
      certificateReferenceScriptUtxo: certificateRef,
    });
    expect(step02.stage).toBe("scanning");
    const scan = await submitTurns(buildSignerWitnessScan, {
      lucid: harness.proverLucid,
      family: "protected-output-signer-missing",
      contracts,
      categoryId: category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: step02.nextThreadOutRef,
      evidence,
      nativeTxCompactCbor: compactHex(adjudicated),
      witnessSetCompactCbor: witnessSetCompactHex(adjudicated),
      referenceScriptUtxo: refs[2]!,
      certificateReferenceScriptUtxo: certificateRef,
    });
    expect(scan.stage).toBe("terminal");
    const minted = await buildAndSubmit(buildSignerWitnessTerminal, {
      lucid: harness.proverLucid,
      family: "protected-output-signer-missing",
      contracts,
      categoryId: category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: scan.nextThreadOutRef,
      evidence,
      referenceScriptUtxo: refs[3]!,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
    expect(minted.fraudProofUnit).toContain(category.categoryId);
  }, 600_000);

  it("proves accepted Dir A using PublishedChunkInclusion on step-01", async () => {
    const harness = await makeFaultProofEmulatorHarness({
      contractOptions: {
        realProtectedOutputSignerMissing: true,
        alwaysFraudProofCatalogue: true,
      },
      registerAdditionalRewardAccounts: registerChunkedVerifyRewardAccount,
    });
    const { steps, contracts, category } = await registeredContracts(harness);
    const nativeTx = nativeTxWith({
      fee: 31n,
      witnesses: () => [decoyWitness(0)],
    });
    const decoyTx = makeNativeTx({ spendInputCbors: [], fee: 37n });
    const block = await buildDecodingBlockFixture({
      operatorVkey: await funderPaymentKeyHash(harness.funderLucid),
      startTime: BigInt(
        alignUnixTimeToEmulatorSlotBoundary(
          harness.funderLucid,
          harness.emulator.now() + 120_000,
        ) - 1,
      ),
      priorLedgerRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      subject: { kind: "normal", nativeTx },
      additionalTransactions: [decoyTx],
    });
    const setup = await submitSetupTx({
      lucid: harness.funderLucid,
      contracts: harness.contracts,
      nonceUtxo: harness.nonceUtxo,
      catalogue: harness.catalogue,
      header: block.header,
    });
    const { refs, certificateRef } = await publishFamilyReferences(
      harness,
      steps,
      "protected-wave2-chunked",
    );
    const evidence = evidenceFor(
      acceptedVerdictSubject(block.nativeTxId),
      nativeTx,
    );
    const init = await buildAndSubmit(buildCommittedFieldShapeInit, {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: contracts as never,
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
    const published = await publishProofChunks({
      lucid: harness.proverLucid,
      signer: harness.proverSigner,
      proofCbor: block.txInclusion!.txMembershipProofCbor,
    });
    expect(published.chunks.length).toBeGreaterThan(0);

    const initThreadOutRef = `${init.txHash}#${init.firstStepOutputIndex.toString()}`;
    const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
      lucid: harness.proverLucid,
      contracts,
      categoryId: category.categoryId,
      family: "protected-output-signer-missing",
      stepIndex: 0,
      threadOutRef: initThreadOutRef,
    });
    const step01 = await buildAndSubmit(
      buildProtectedOutputSignerMissingStep01Accepted,
      {
        lucid: harness.proverLucid,
        blueprint: harness.realBlueprint,
        network,
        contracts,
        signer: harness.proverSigner,
        evidence,
        threadUtxo,
        threadToken,
        stateQueueBlockOutRef: setup.fraudulentBlockOutRef,
        txInclusion: block.txInclusion!,
        publishedProofChunks: published.chunks,
        referenceScriptUtxo: refs[0]!,
        witnessReferenceScripts: harness.witnessReferenceScripts,
      },
    );
    const step02 = await submitTurns(buildProtectedOutputSignerMissingStep02, {
      lucid: harness.proverLucid,
      contracts,
      categoryId: category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: step01.nextThreadOutRef,
      evidence,
      nativeTxCompactCbor: compactHex(nativeTx),
      witnessSetCompactCbor: witnessSetCompactHex(nativeTx),
      referenceScriptUtxo: refs[1]!,
      certificateReferenceScriptUtxo: certificateRef,
    });
    const scan = await submitTurns(buildSignerWitnessScan, {
      lucid: harness.proverLucid,
      family: "protected-output-signer-missing",
      contracts,
      categoryId: category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: step02.nextThreadOutRef,
      evidence,
      nativeTxCompactCbor: compactHex(nativeTx),
      witnessSetCompactCbor: witnessSetCompactHex(nativeTx),
      referenceScriptUtxo: refs[2]!,
      certificateReferenceScriptUtxo: certificateRef,
    });
    const minted = await buildAndSubmit(buildSignerWitnessTerminal, {
      lucid: harness.proverLucid,
      family: "protected-output-signer-missing",
      contracts,
      categoryId: category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: scan.nextThreadOutRef,
      evidence,
      referenceScriptUtxo: refs[3]!,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
    expect(minted.fraudProofUnit).toContain(category.categoryId);
  }, 600_000);
});
