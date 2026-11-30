import {
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import { type FieldOpening } from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type Script,
  type UTxO,
} from "@lucid-evolution/lucid";

import { isPrerequisiteTurn } from "../fault-proof-turn.js";
import { reuseOrCertifyFaultProofFieldCarriage } from "../field-opening.certify-fault-proof-field-carriage.js";
import {
  faultProofFieldOpening,
  publishFaultProofFieldCarriage,
} from "../field-opening.publish-fault-proof-field-carriage.js";
import {
  type LinearFaultContracts,
  requireLinearFaultReferenceScript,
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { buildLinearFaultContinue } from "../linear-fault-submit.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import type { ProofMaterialsAccess } from "../workflow/proof-materials-view.js";
import type { SignerWitnessScanEvidence } from "./evidence.js";
import { planSignerWitnessOpening } from "./field-plans.js";
import {
  SignerWitnessScanDatumSchema,
  SignerWitnessScanRedeemerSchema,
  SignerWitnessTerminalDatumSchema,
} from "./schemas.js";
import { planSignerWitnessScanTurn } from "./signer-witness-scan.js";

/** The scan sits at step index 2 and the terminal at 3 in the
 * protected-output chain. */
export const SIGNER_WITNESS_SCAN_STEP_INDEX = 2;
export const SIGNER_WITNESS_TERMINAL_STEP_INDEX = 3;

/** Where a family's chain places the shared scan and its terminal. */
export type SignerWitnessStepIndexes = Readonly<{
  scan: number;
  terminal: number;
}>;

export const PROTECTED_OUTPUT_SIGNER_WITNESS_STEP_INDEXES: SignerWitnessStepIndexes =
  Object.freeze({
    scan: SIGNER_WITNESS_SCAN_STEP_INDEX,
    terminal: SIGNER_WITNESS_TERMINAL_STEP_INDEX,
  });

export type SignerWitnessScanContracts = LinearFaultContracts & {
  readonly fieldPreimageCertificatePolicyId: string;
  readonly fieldPreimageCertificateMintingScript: Script;
};

type ScanState = {
  subject: { transaction_id: string };
  witness_set_hash: string;
  payment_credential: string;
  checkpoint_hash: string;
};

/**
 * One turn of the shared signer-witness scan: the opening turn when the
 * thread's checkpoint is empty, a resume otherwise. The turn continues at the
 * scan, or writes the verdict to the terminal once the signer is found or the
 * field is exhausted.
 */
export const buildSignerWitnessScan = async ({
  lucid,
  family,
  stepIndexes = PROTECTED_OUTPUT_SIGNER_WITNESS_STEP_INDEXES,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  evidence,
  nativeTxCompactCbor,
  witnessSetCompactCbor,
  referenceScriptUtxo,
  certificateReferenceScriptUtxo,
  publishCarriage = false,
  publishedCarriageUtxos,
  certificateUtxo: suppliedCertificateUtxo,
  materials,
}: {
  readonly lucid: LucidEvolution;
  /** The family name used in labels and errors. */
  readonly family: string;
  /** The family's scan and terminal positions; the protected-output
   * chain's by default. */
  readonly stepIndexes?: SignerWitnessStepIndexes;
  readonly contracts: SignerWitnessScanContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly evidence: SignerWitnessScanEvidence;
  readonly nativeTxCompactCbor: string;
  readonly witnessSetCompactCbor: string;
  readonly referenceScriptUtxo: UTxO;
  readonly certificateReferenceScriptUtxo?: UTxO;
  readonly publishCarriage?: boolean;
  /** Carriage an earlier turn already published, reused instead. */
  readonly publishedCarriageUtxos?: readonly UTxO[];
  /** A certificate an earlier turn already minted, reused instead. */
  readonly certificateUtxo?: UTxO;
  /** The workflow's view of its proof-materials address, on a workflow. */
  readonly materials?: ProofMaterialsAccess;
}) => {
  const stepIndex = stepIndexes.scan;
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    lucid,
    contracts,
    categoryId,
    family,
    stepIndex,
    threadOutRef,
  });
  const state = requireLinearFaultStepState<ScanState>({
    threadUtxo,
    signer,
    schema: SignerWitnessScanDatumSchema as never,
    family,
    stepIndex,
  });
  if (
    state.subject.transaction_id !== evidence.subject.transaction_id ||
    state.witness_set_hash !== evidence.witnessSetHashHex ||
    state.payment_credential !== evidence.paymentCredentialHex
  )
    throw new Error(`${family}: scan state changed`);
  const label = `${family} address witnesses`;
  const planned = planSignerWitnessOpening({
    evidence,
    nativeTxCompactCbor,
    witnessSetCompactCbor,
    owner: signer.paymentKeyHash,
    publish: publishCarriage,
    label,
  });
  const turn = planSignerWitnessScanTurn({
    checkpoints: evidence.checkpoints,
    txId: evidence.subject.transaction_id,
    itemCount: planned.itemCount,
    totalLength: planned.preimage.length,
    checkpointHash: state.checkpoint_hash,
  });
  signer.selectWallet(lucid);
  const carriageUtxos =
    publishedCarriageUtxos ??
    (await publishFaultProofFieldCarriage({
      materials,
      lucid,
      signer,
      planned,
      publisherAddress: signer.proofMaterialsAddress,
      label,
    }));
  if (isPrerequisiteTurn(carriageUtxos)) return carriageUtxos;
  const certificateUtxo =
    suppliedCertificateUtxo ??
    (planned.plan.tier === "Certified"
      ? await reuseOrCertifyFaultProofFieldCarriage({
          lucid,
          network: lucid.config().network!,
          signer,
          planned,
          certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
          certificateMintingScript:
            contracts.fieldPreimageCertificateMintingScript,
          certificateReferenceScriptUtxo,
          missingReferenceScript: `${family}: certified scan requires certificate reference script`,
          chunkUtxos: carriageUtxos,
          compactCbor: nativeTxCompactCbor,
          witnessSetCompactCbor,
        })
      : undefined);
  if (isPrerequisiteTurn(certificateUtxo)) return certificateUtxo;
  const stepReference = requireLinearFaultReferenceScript({
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[stepIndex]!.spendingScriptHash,
    family,
    stepIndex,
  });
  const nextStep =
    contracts.steps[turn.terminal ? stepIndexes.terminal : stepIndex]!;
  const nextDatum = turn.terminal
    ? Data.to(
        {
          fraud_prover: signer.paymentKeyHash,
          data: {
            subject: evidence.subject,
            signer_required: true,
            signer_present: turn.signerPresent,
          },
        } as never,
        SignerWitnessTerminalDatumSchema as never,
      )
    : Data.to(
        {
          fraud_prover: signer.paymentKeyHash,
          data: { ...state, checkpoint_hash: turn.nextCheckpointHash! },
        } as never,
        SignerWitnessScanDatumSchema as never,
      );
  const outputMatches = computationThreadOutputPredicate({
    address: nextStep.spendingScriptAddress,
    datum: nextDatum,
    unit: threadToken.unit,
  });
  const role = `${family} scan`;
  let outputIndex: bigint | undefined;
  const redeemer = ((ctx) => {
    const opening: FieldOpening = faultProofFieldOpening({
      planned,
      referenceInputs: ctx.referenceInputs,
      certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
      label,
    });
    requireOwnSpendPurpose(ctx, threadUtxo, role);
    const inputIndex = requireInputIndex(ctx, threadUtxo, role);
    outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      outputMatches,
      `${role} output`,
    );
    return Data.to(
      {
        Continue: [
          {
            input_index: inputIndex,
            output_index: outputIndex,
            witnesses_opening: opening,
            checkpoint_cbor: turn.checkpointCbor,
          },
        ],
      } as never,
      SignerWitnessScanRedeemerSchema as never,
    );
  }) satisfies BuildTxWithRedeemer;
  const transaction = await buildLinearFaultContinue({
    lucid,
    signer,
    threadUtxo,
    threadUnit: threadToken.unit,
    stepReference,
    stepScript: contracts.steps[stepIndex]!.spendingScript,
    stepRole: role,
    nextAddress: nextStep.spendingScriptAddress,
    nextDatum,
    redeemer,
    carriageUtxos,
    extraReferenceInputs:
      certificateUtxo === undefined ? [] : [certificateUtxo],
  });
  if (outputIndex === undefined)
    throw new Error(`${family}: scan layout unresolved`);
  return {
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${outputIndex.toString()}`,
    stage: turn.terminal ? ("terminal" as const) : ("scanning" as const),
    terminal: turn.terminal,
    nextCursor: turn.nextCursor,
    carriageTier: planned.plan.tier,
    carriageUtxos,
    certificateUtxo,
  };
};
