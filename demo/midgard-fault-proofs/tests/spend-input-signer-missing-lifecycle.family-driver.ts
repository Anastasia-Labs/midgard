import {
  type Header,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  type BuildTxWithRedeemer,
  Data,
  type UTxO,
} from "@lucid-evolution/lucid";

import { buildCommittedFieldShapeInit } from "../src/committed-field-shape/submit-committed-field-shape-init.js";
import {
  requireLinearFaultReferenceScript,
  requireLinearFaultThreadUtxo,
} from "../src/linear-fault-family.js";
import { buildLinearFaultFinalize } from "../src/linear-fault-finalize.js";
import { buildLinearFaultContinue } from "../src/linear-fault-submit.js";
import { submitRemoveFraudulentBlock } from "../src/remove-fraudulent-block.submit-remove-fraudulent-block.js";
import { SignerWitnessTerminalRedeemerSchema } from "../src/signer-witness-scan/schemas.js";
import { buildSignerWitnessScan } from "../src/signer-witness-scan/submit-scan.js";
import { buildSignerWitnessTerminal } from "../src/signer-witness-scan/submit-terminal.js";
import { SPEND_INPUT_SIGNER_WITNESS_STEP_INDEXES } from "../src/spend-input-signer-missing/contracts.js";
import {
  SpendInputSignerStep01PreStateRedeemerSchema,
  SpendInputSignerStep02DatumSchema,
} from "../src/spend-input-signer-missing/schemas.js";
import type { SpendInputSignerMissingEvidence } from "../src/spend-input-signer-missing/spend-input-signer-missing.js";
import { buildSpendInputSignerMissingStep01Accepted } from "../src/spend-input-signer-missing/submit-step-01-accepted.js";
import { buildSpendInputSignerMissingStep01Forced } from "../src/spend-input-signer-missing/submit-step-01-forced.js";
import {
  buildSpendInputSignerMissingStep01PreState,
  type SpendInputSignerPreStateSource,
} from "../src/spend-input-signer-missing/submit-step-01-pre-state.js";
import { buildSpendInputSignerMissingStep02 } from "../src/spend-input-signer-missing/submit-step-02.js";
import { type SubmitStep01TxInclusion } from "../src/step-support.js";
import { computationThreadOutputPredicate } from "../src/tx-layout.js";
import {
  FAMILY,
  type Family,
  type Harness,
  network,
} from "./spend-input-signer-missing-lifecycle.registered-contracts.js";
import { captureEmulatorSubmission } from "./support/emulator/measurement.js";
import { publishRemovalReferenceScripts } from "./support/emulator/reference-scripts.publish-fault-proof-witness-reference-scripts.js";
import { buildRemovalDeploymentInfo } from "./support/emulator/removal-deployment.build-removal-deployment-info.js";
import { submitFamilyCancel } from "./support/linear-fault-cancel.js";
import {
  buildAndSubmit,
  buildAndSubmitTransaction,
  submitTurns,
} from "./support/submit-steps.js";

const { scan: SCAN_STEP_INDEX, terminal: TERMINAL_STEP_INDEX } =
  SPEND_INPUT_SIGNER_WITNESS_STEP_INDEXES;

/** Thin step drivers over one harness, family, and reference set. */
export const familyDriver = (
  harness: Harness,
  family: Family,
  references: readonly UTxO[],
  certificateReference: UTxO,
) => {
  const { contracts, category } = family;
  const lucid = harness.proverLucid;
  const signer = harness.proverSigner;
  const categoryId = category.categoryId;
  const init = (blockOutRef: string) =>
    buildAndSubmit(buildCommittedFieldShapeInit, {
      lucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: contracts as never,
      category,
      catalogue: {
        policyId: harness.contracts.fraudProofCatalogue.policyId,
        spendingScriptAddress:
          harness.contracts.fraudProofCatalogue.spendingScriptAddress,
        root: family.catalogue.root,
      },
      signer,
      fraudulentBlockOutRef: blockOutRef,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
  const initThread = async (blockOutRef: string) => {
    const result = await init(blockOutRef);
    return {
      result,
      threadOutRef: `${result.txHash}#${result.firstStepOutputIndex.toString()}`,
    };
  };
  const threadUtxoAt = async (threadOutRef: string) => {
    const [txHash, outputIndex] = threadOutRef.split("#");
    const [utxo] = await lucid.utxosByOutRef([
      { txHash: txHash!, outputIndex: Number(outputIndex) },
    ]);
    if (utxo === undefined) throw new Error(`thread ${threadOutRef} absent`);
    return utxo;
  };
  const step01Accepted = async (
    thread: Awaited<ReturnType<typeof initThread>>,
    evidence: SpendInputSignerMissingEvidence,
    blockOutRef: string,
    txInclusion: SubmitStep01TxInclusion,
  ) =>
    buildAndSubmit(buildSpendInputSignerMissingStep01Accepted, {
      lucid,
      blueprint: harness.realBlueprint,
      network,
      contracts,
      signer,
      evidence,
      threadUtxo: await threadUtxoAt(thread.threadOutRef),
      threadToken: {
        unit: thread.result.computationThreadUnit,
        fraudulentHeaderHash: thread.result.fraudulentHeaderHash,
      },
      stateQueueBlockOutRef: blockOutRef,
      txInclusion,
      referenceScriptUtxo: references[0]!,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
  const step01Forced = (
    threadOutRef: string,
    evidence: SpendInputSignerMissingEvidence,
    forcedSource: Readonly<Record<string, unknown>>,
  ) =>
    buildAndSubmit(buildSpendInputSignerMissingStep01Forced, {
      lucid,
      contracts,
      categoryId,
      signer,
      threadOutRef,
      evidence,
      forcedSource,
      referenceScriptUtxo: references[0]!,
    });
  const step01PreState = (
    threadOutRef: string,
    evidence: SpendInputSignerMissingEvidence,
    preState: SpendInputSignerPreStateSource,
  ) =>
    buildAndSubmit(buildSpendInputSignerMissingStep01PreState, {
      lucid,
      contracts,
      categoryId,
      signer,
      threadOutRef,
      evidence,
      preState,
      referenceScriptUtxo: references[1]!,
    });
  /**
   * The pre-state step with its openings and successor prior root handed to
   * the validator verbatim, past the builder's own pre-check; each defaults
   * to the honest value.
   */
  const step01PreStateRaw = async ({
    threadOutRef,
    evidence,
    preState,
    header = preState.header,
    eventMembership = preState.eventMembership,
    stepMembership = preState.stepMembership,
    priorRoot = stepMembership.value.pre_utxos_root,
  }: {
    readonly threadOutRef: string;
    readonly evidence: SpendInputSignerMissingEvidence;
    readonly preState: SpendInputSignerPreStateSource;
    readonly header?: Header;
    readonly eventMembership?: SpendInputSignerPreStateSource["eventMembership"];
    readonly stepMembership?: SpendInputSignerPreStateSource["stepMembership"];
    readonly priorRoot?: string;
  }) => {
    const role = `${FAMILY} raw step-01 pre-state`;
    const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
      lucid,
      contracts,
      categoryId,
      family: FAMILY,
      stepIndex: 1,
      threadOutRef,
    });
    signer.selectWallet(lucid);
    const nextDatum = Data.to(
      {
        fraud_prover: signer.paymentKeyHash,
        data: {
          subject: evidence.subject,
          input_index: evidence.inputIndex,
          prior_root: priorRoot,
          witness_set_hash: evidence.witnessSetHashHex,
        },
      } as never,
      SpendInputSignerStep02DatumSchema as never,
    );
    const outputMatches = computationThreadOutputPredicate({
      address: contracts.steps[2].spendingScriptAddress,
      datum: nextDatum,
      unit: threadToken.unit,
    });
    const redeemer = ((ctx) => {
      requireOwnSpendPurpose(ctx, threadUtxo, role);
      return Data.to(
        {
          Continue: [
            {
              input_index: requireInputIndex(ctx, threadUtxo, role),
              output_index: requireUniqueOutputIndex(
                ctx.outputs,
                outputMatches,
                role,
              ),
              header,
              event_membership: eventMembership,
              step_membership: stepMembership,
            },
          ],
        } as never,
        SpendInputSignerStep01PreStateRedeemerSchema as never,
      );
    }) satisfies BuildTxWithRedeemer;
    return buildAndSubmitTransaction(buildLinearFaultContinue, {
      lucid,
      signer,
      threadUtxo,
      threadUnit: threadToken.unit,
      stepReference: requireLinearFaultReferenceScript({
        utxo: references[1]!,
        expectedScriptHash: contracts.steps[1].spendingScriptHash,
        family: FAMILY,
        stepIndex: 1,
      }),
      stepScript: contracts.steps[1].spendingScript,
      stepRole: role,
      nextAddress: contracts.steps[2].spendingScriptAddress,
      nextDatum,
      redeemer,
      awaitConfirmation: true,
    });
  };
  const step02 = (
    threadOutRef: string,
    evidence: SpendInputSignerMissingEvidence,
    nativeTxCompactCbor: string,
    witnessSetCompactCbor: string,
  ) =>
    submitTurns(buildSpendInputSignerMissingStep02, {
      lucid,
      network,
      contracts,
      categoryId,
      signer,
      threadOutRef,
      evidence,
      nativeTxCompactCbor,
      witnessSetCompactCbor,
      referenceScriptUtxo: references[2]!,
      membershipReferenceScriptUtxo:
        harness.witnessReferenceScripts.phasMembershipWithdraw!,
      certificateReferenceScriptUtxo: certificateReference,
    });
  /** One turn of the shared scan: the opening turn or a resume. */
  const scan = (
    threadOutRef: string,
    evidence: SpendInputSignerMissingEvidence,
    nativeTxCompactCbor: string,
    witnessSetCompactCbor: string,
  ) =>
    submitTurns(buildSignerWitnessScan, {
      lucid,
      family: FAMILY,
      stepIndexes: SPEND_INPUT_SIGNER_WITNESS_STEP_INDEXES,
      contracts,
      categoryId,
      signer,
      threadOutRef,
      evidence,
      nativeTxCompactCbor,
      witnessSetCompactCbor,
      referenceScriptUtxo: references[SCAN_STEP_INDEX]!,
      certificateReferenceScriptUtxo: certificateReference,
    });
  const terminal = (
    threadOutRef: string,
    evidence: SpendInputSignerMissingEvidence,
  ) =>
    buildAndSubmit(buildSignerWitnessTerminal, {
      lucid,
      family: FAMILY,
      stepIndexes: SPEND_INPUT_SIGNER_WITNESS_STEP_INDEXES,
      contracts,
      categoryId,
      signer,
      threadOutRef,
      evidence,
      referenceScriptUtxo: references[TERMINAL_STEP_INDEX]!,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
  const cancel = (threadOutRef: string, stepIndex: number) =>
    submitFamilyCancel("spend-input-signer-missing", {
      lucid,
      contracts,
      categoryId,
      signer,
      threadOutRef,
      referenceScriptUtxo: references[stepIndex]!,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
  /**
   * The generic finalizer over a terminal thread, with no family evidence in
   * the way: this is what an honest terminal has to be refused by, on chain.
   */
  const finalizeDirect = async (threadOutRef: string) => {
    const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
      lucid,
      contracts,
      categoryId,
      family: FAMILY,
      stepIndex: TERMINAL_STEP_INDEX,
      threadOutRef,
    });
    return buildAndSubmit(buildLinearFaultFinalize, {
      lucid,
      family: FAMILY,
      stepIndex: TERMINAL_STEP_INDEX,
      step: contracts.steps[TERMINAL_STEP_INDEX],
      computationThread: contracts.computationThread,
      fraudProof: contracts.fraudProof,
      signer,
      threadUtxo,
      threadToken,
      spendRedeemerSchema: SignerWitnessTerminalRedeemerSchema,
      buildFamilyArgs: ({
        inputIndex,
        outputIndex,
        fraudProofMintRedeemerIndex,
      }) => ({
        input_index: inputIndex,
        output_index: outputIndex,
        fraud_proof_mint_redeemer_index: fraudProofMintRedeemerIndex,
      }),
      referenceScriptUtxo: references[TERMINAL_STEP_INDEX]!,
      witnessReferenceScripts: harness.witnessReferenceScripts,
      awaitConfirmation: true,
    });
  };
  /** Runs the scan from its opening turn to the terminal, returning every
   * capture. */
  const scanToTerminal = async (
    threadOutRef: string,
    evidence: SpendInputSignerMissingEvidence,
    nativeTxCompactCbor: string,
    witnessSetCompactCbor: string,
  ) => {
    const captureTurn = (outRef: string) =>
      captureEmulatorSubmission(harness.emulator, () =>
        scan(outRef, evidence, nativeTxCompactCbor, witnessSetCompactCbor),
      );
    const scans: Awaited<ReturnType<typeof captureTurn>>[] = [];
    let outRef = threadOutRef;
    for (;;) {
      const turn = await captureTurn(outRef);
      scans.push(turn);
      outRef = turn.result.nextThreadOutRef;
      if (turn.result.stage === "terminal") break;
    }
    return { scans, threadOutRef: outRef };
  };
  const removal = async (headerHash: string) => {
    const removalReferences = await publishRemovalReferenceScripts({
      lucid,
      contracts: harness.contracts,
    });
    // A registered family resolves removal through the canonical catalogue:
    // the manifest's fraudProofSpendInputSignerMissing entries carry the
    // registered chain the harness built.
    const deploymentInfo = buildRemovalDeploymentInfo(
      harness.contracts,
      family.catalogue,
      { removalReferenceScripts: removalReferences.published },
    );
    const now = BigInt(harness.emulator.now());
    return captureEmulatorSubmission(harness.emulator, () =>
      submitRemoveFraudulentBlock({
        lucid,
        blueprint: harness.realBlueprint,
        deploymentInfo,
        network,
        signer,
        fraudCategory: "spendInputSignerMissing",
        fraudulentHeaderHash: headerHash,
        requireReferenceScripts: true,
        awaitConfirmation: true,
        validFrom: now > 120_000n ? now - 120_000n : 0n,
        validTo: now + 300_000n,
      }),
    );
  };
  return {
    initThread,
    step01Accepted,
    step01Forced,
    step01PreState,
    step01PreStateRaw,
    step02,
    scan,
    terminal,
    cancel,
    finalizeDirect,
    scanToTerminal,
    removal,
  };
};
