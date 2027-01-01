/**
 * `missing-signature` step-01 Arm 3 (`ForcedAcceptedContinue`) submitter.
 *
 * Opens an authenticated `ForcedTxValid` forced-transaction leaf via
 * `popenForcedSubjectV1` and hands the 3-field `[txId, wsHash, 1]` state to
 * `step_02`, allowing `step_02 -> step_04` to convict a forced transaction
 * wrongfully accepted without a required signer.
 */
import {
  forcedLeafMembershipV1,
  type ForcedTransactionSourceMembershipProof,
  type Header,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  encodeMissingSignatureStep02Datum,
  MissingSignatureStep01CarriedSpendRedeemer,
  proofThreadDirectionOfForcedLeaf,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  requireLinearFaultReferenceScript,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { buildLinearFaultContinue } from "../linear-fault-submit.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { requireInitialStepDatum } from "../step-support.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import type { LocallyEvaluatedTransaction } from "../workflow/transaction-boundary.js";
import {
  MISSING_SIGNATURE_CATEGORY_LABEL,
  type MissingSignatureContracts,
} from "./contracts.js";
import {
  missingSignatureStepLabel,
  missingSignatureSubmitError,
} from "./submit-common.js";

const STEP_LABEL = `${missingSignatureStepLabel(0)} forced-accepted`;

export type MissingSignatureStep01ForcedAcceptedBuild = {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly walletSource: string;
  readonly proverAddress: string;
  readonly fraudProver: string;
  readonly threadOutRef: string;
  readonly nextThreadOutRef: string;
  readonly fraudulentHeaderHash: string;
  readonly computationThreadUnit: string;
  readonly secondStepAddress: string;
  readonly nativeTxId: string;
  readonly verifiedWitnessSetHash: string;
  readonly sourceKind: 1n;
  readonly inputIndex: number;
  readonly outputIndex: number;
};

export const buildMissingSignatureStep01ForcedAccepted = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  verifiedTxId,
  verifiedWitnessSetHash,
  forcedSource,
  referenceScriptUtxo,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: MissingSignatureContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly verifiedTxId: string;
  readonly verifiedWitnessSetHash: string;
  readonly forcedSource: Readonly<{
    header: Header;
    membership: ForcedTransactionSourceMembershipProof;
  }>;
  readonly referenceScriptUtxo: UTxO;
}): Promise<MissingSignatureStep01ForcedAcceptedBuild> => {
  if (proofThreadDirectionOfForcedLeaf(forcedSource.membership.value) !== 0n) {
    throw missingSignatureSubmitError(
      "ForcedAcceptedContinue requires a ForcedTxValid forced leaf.",
    );
  }
  const normalizedTxId = verifiedTxId.toLowerCase();
  const normalizedWsHash = verifiedWitnessSetHash.toLowerCase();
  if (forcedSource.membership.value.tx_id.toLowerCase() !== normalizedTxId) {
    throw missingSignatureSubmitError(
      "ForcedAcceptedContinue leaf tx_id does not match verifiedTxId.",
    );
  }
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    family: MISSING_SIGNATURE_CATEGORY_LABEL,
    lucid,
    contracts,
    categoryId,
    stepIndex: 0,
    threadOutRef,
  });
  requireInitialStepDatum({ threadUtxo, signer });
  signer.selectWallet(lucid);
  const stepReference = requireLinearFaultReferenceScript({
    family: MISSING_SIGNATURE_CATEGORY_LABEL,
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[0].spendingScriptHash,
    stepIndex: 0,
  });
  const step02Datum = encodeMissingSignatureStep02Datum({
    fraud_prover: signer.paymentKeyHash,
    data: {
      verified_tx_id: normalizedTxId,
      verified_witness_set_hash: normalizedWsHash,
      source_kind: 1n,
    },
  });
  const step02OutputMatches = computationThreadOutputPredicate({
    address: contracts.steps[1].spendingScriptAddress,
    datum: step02Datum,
    unit: threadToken.unit,
  });
  let layout:
    | { readonly inputIndex: bigint; readonly outputIndex: bigint }
    | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, STEP_LABEL);
    const resolved = {
      inputIndex: requireInputIndex(ctx, threadUtxo, STEP_LABEL),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        step02OutputMatches,
        `${STEP_LABEL} output`,
      ),
    };
    layout = resolved;
    return Data.to(
      {
        ForcedAcceptedContinue: {
          input_index: resolved.inputIndex,
          output_index: resolved.outputIndex,
          header: forcedSource.header,
          membership: forcedLeafMembershipV1(forcedSource.membership),
        },
      },
      MissingSignatureStep01CarriedSpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const transaction = await buildLinearFaultContinue({
    lucid,
    signer,
    threadUtxo,
    threadUnit: threadToken.unit,
    stepReference,
    stepScript: contracts.steps[0].spendingScript,
    stepRole: STEP_LABEL,
    nextAddress: contracts.steps[1].spendingScriptAddress,
    nextDatum: step02Datum,
    redeemer,
  });
  if (layout === undefined) {
    throw missingSignatureSubmitError(
      "BuildTxWithRedeemer did not resolve the forced-accepted step-01 layout.",
    );
  }
  return {
    transaction,
    walletSource: signer.source,
    proverAddress: signer.address,
    fraudProver: signer.paymentKeyHash,
    threadOutRef,
    nextThreadOutRef: `${transaction.txHash}#${layout.outputIndex.toString()}`,
    fraudulentHeaderHash: threadToken.fraudulentHeaderHash,
    computationThreadUnit: threadToken.unit,
    secondStepAddress: contracts.steps[1].spendingScriptAddress,
    nativeTxId: normalizedTxId,
    verifiedWitnessSetHash: normalizedWsHash,
    sourceKind: 1n,
    inputIndex: Number(layout.inputIndex),
    outputIndex: Number(layout.outputIndex),
  };
};
