/**
 * `missing-signature` step-01 submitter.
 *
 * Binds the accused transaction to the disputed block's counted
 * `transactions_root` (supporting both `RedeemerCarriedInclusion` and
 * `PublishedChunkInclusion` via `mpf_chunked_verify`) and forwards the §2.5
 * anchor into thread state: the transaction id plus the `witness_set_hash`
 * read off the block-committed compact structure. §3's id preimage is the
 * body alone, so this forwarded hash is the only bridge step-04's
 * witness-field opening can anchor to.
 *
 * Unlike `invalid-signature` step-01, no witness-set compact is taken here:
 * this family touches the witness set only at step-04, which opens field 7
 * through the §8.8 door against the anchored hash. Step-01 forwards the
 * commitment, nothing more.
 */
import {
  HUB_ORACLE_ASSET_NAME,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireReferenceInputIndex,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  MissingSignatureStep01CarriedSpendRedeemer,
  MissingSignatureStep02Datum,
  type MissingSignatureStep02State,
  missingSignatureStep02StateFromVerifiedTx,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  credentialToAddress,
  Data,
  type LucidEvolution,
  type Network,
  scriptHashToCredential,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  requireLinearFaultReferenceScript,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { prepareNativeTxInclusionCarriage } from "../native-inclusion-carriage.js";
import type { PublishedProofChunk } from "../proof-chunk-carriage.js";
import {
  fetchUtxoByOutRef,
  parseOutRef,
  requireSingletonUtxo,
  type ResolvedProverSigner,
  resolveFraudulentHeaderHash,
} from "../runtime.js";
import { completeStep, finishStep, fundStep } from "../step-completion.js";
import {
  requireInitialStepDatum,
  requireNativeTxMatchesCompactCbor,
  type SubmitStep01TxInclusion,
} from "../step-support.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import { type FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import { type LocallyEvaluatedTransaction } from "../workflow/transaction-boundary.js";
import {
  MISSING_SIGNATURE_CATEGORY_LABEL,
  type MissingSignatureContracts,
} from "./contracts.js";
import {
  missingSignatureStepLabel,
  missingSignatureSubmitError,
} from "./submit-common.js";

const STEP_LABEL = missingSignatureStepLabel(0);

export type MissingSignatureStep01Build = {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly walletSource: string;
  readonly proverAddress: string;
  readonly fraudProver: string;
  readonly threadOutRef: string;
  readonly nextThreadOutRef: string;
  readonly stateQueueBlockOutRef: string;
  readonly fraudulentHeaderHash: string;
  readonly computationThreadUnit: string;
  readonly secondStepAddress: string;
  readonly nativeTxId: string;
  /**
   * The `witness_set_hash` this step read off the compact structure the
   * block's `transactions_root` committed and wrote into thread state — the
   * second half of the §2.5 anchor, consumed by step-04's `WitnessAnchor`.
   */
  readonly verifiedWitnessSetHash: string;
  readonly inputIndex: number;
  readonly outputIndex: number;
};

type MissingSignatureStep01Layout = {
  readonly inputIndex: bigint;
  readonly outputIndex: bigint;
  readonly hubOracleRefInputIndex: bigint;
  readonly stateQueueNodeRefInputIndex: bigint;
};

export const buildMissingSignatureStep01 = async ({
  lucid,
  blueprint,
  network,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  stateQueueBlockOutRef,
  txInclusion,
  publishedProofChunks,
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly blueprint: unknown;
  readonly network: Network;
  readonly contracts: MissingSignatureContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly stateQueueBlockOutRef: string;
  readonly txInclusion: SubmitStep01TxInclusion;
  /** Published MPF proof chunks for tier-3 `PublishedChunkInclusion`. */
  readonly publishedProofChunks?: readonly PublishedProofChunk[];
  /** §2.3: the published step-01 reference script (required; never inline). */
  readonly referenceScriptUtxo: UTxO;
  /** Required published witness reference scripts for this transaction. */
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}): Promise<MissingSignatureStep01Build> => {
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    family: MISSING_SIGNATURE_CATEGORY_LABEL,
    lucid,
    contracts,
    categoryId,
    stepIndex: 0,
    threadOutRef,
  });
  requireInitialStepDatum({ threadUtxo, signer });

  const [hubOracleUtxo, stateQueueBlockUtxo] = await Promise.all([
    requireSingletonUtxo({
      lucid,
      address: credentialToAddress(
        network,
        scriptHashToCredential(contracts.hubOraclePolicyId),
      ),
      unit: toUnit(contracts.hubOraclePolicyId, HUB_ORACLE_ASSET_NAME),
      label: `${MISSING_SIGNATURE_CATEGORY_LABEL} step-01 hub oracle`,
    }),
    fetchUtxoByOutRef({
      lucid,
      outRef: parseOutRef(stateQueueBlockOutRef, "--state-queue-block-out-ref"),
      label: `${MISSING_SIGNATURE_CATEGORY_LABEL} state-queue block UTxO`,
    }),
  ]);
  const stateQueueHeaderHash = resolveFraudulentHeaderHash({
    stateQueuePolicyId: contracts.stateQueuePolicyId,
    fraudulentBlockUtxo: stateQueueBlockUtxo,
  });
  if (stateQueueHeaderHash !== threadToken.fraudulentHeaderHash) {
    throw missingSignatureSubmitError(
      `state-queue block header hash ${stateQueueHeaderHash} does not match computation-thread header hash ${threadToken.fraudulentHeaderHash}.`,
    );
  }

  // The supplied full transaction must re-encode to the compact bytes whose
  // id the membership proof binds — a divergent pair would burn the
  // submission on the validator's own derivation.
  requireNativeTxMatchesCompactCbor(txInclusion);
  const verifiedWitnessSetHash = txInclusion.nativeTx.witness_set_hash;
  const step02State: MissingSignatureStep02State =
    missingSignatureStep02StateFromVerifiedTx({
      verifiedTxId: txInclusion.nativeTxId,
      verifiedWitnessSetHash,
    });

  const chunks = publishedProofChunks ?? [];
  const funding = await fundStep(lucid, {
    signer,
    excluding: chunks.map(({ utxo }) => utxo),
  });
  const stepReference = requireLinearFaultReferenceScript({
    family: MISSING_SIGNATURE_CATEGORY_LABEL,
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[0].spendingScriptHash,
    stepIndex: 0,
  });
  const inclusionCarriage = prepareNativeTxInclusionCarriage({
    blueprint,
    network,
    txInclusion,
    publishedProofChunks: chunks,
    baseReferenceInputs: [hubOracleUtxo, stateQueueBlockUtxo, stepReference],
    witnessReferenceScripts,
    label: STEP_LABEL,
  });
  const step02Datum = Data.to(
    { fraud_prover: signer.paymentKeyHash, data: step02State },
    MissingSignatureStep02Datum,
  );
  const step02OutputMatches = computationThreadOutputPredicate({
    address: contracts.steps[1].spendingScriptAddress,
    datum: step02Datum,
    unit: threadToken.unit,
  });
  let resolvedLayout: MissingSignatureStep01Layout | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, STEP_LABEL);
    const layout: MissingSignatureStep01Layout = {
      inputIndex: requireInputIndex(ctx, threadUtxo, STEP_LABEL),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        step02OutputMatches,
        `${STEP_LABEL} output`,
      ),
      hubOracleRefInputIndex: requireReferenceInputIndex(
        ctx,
        hubOracleUtxo,
        `${STEP_LABEL} hub oracle`,
      ),
      stateQueueNodeRefInputIndex: requireReferenceInputIndex(
        ctx,
        stateQueueBlockUtxo,
        `${STEP_LABEL} state-queue node`,
      ),
    };
    resolvedLayout = layout;
    const inclusion = inclusionCarriage.redeemer(ctx, {
      input_index: layout.inputIndex,
      output_index: layout.outputIndex,
      hub_ref_input_index: layout.hubOracleRefInputIndex,
      state_queue_node_ref_input_index: layout.stateQueueNodeRefInputIndex,
    });
    return Data.to(
      {
        Continue: [inclusion],
      },
      MissingSignatureStep01CarriedSpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const threadAssets = {
    lovelace: threadUtxo.assets.lovelace ?? 0n,
    [threadToken.unit]: 1n,
  };

  const base = funding.tx
    .collectFrom([threadUtxo], redeemer)
    .readFrom(inclusionCarriage.referenceInputs)
    .pay.ToContract(
      contracts.steps[1].spendingScriptAddress,
      { kind: "inline", value: step02Datum },
      threadAssets,
    );
  const tx = inclusionCarriage.attachWithdrawal(base);
  const signed = await completeStep(tx, funding);
  if (resolvedLayout === undefined) {
    throw missingSignatureSubmitError(
      "BuildTxWithRedeemer did not resolve the step-01 layout.",
    );
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof missing-signature step-01",
        utxo: referenceScriptUtxo,
        expectedScript: contracts.steps[0].spendingScript,
      },
      ...inclusionCarriage.referenceScriptCandidates,
    ],
  });

  return {
    transaction,
    walletSource: signer.source,
    proverAddress: signer.address,
    fraudProver: signer.paymentKeyHash,
    threadOutRef,
    nextThreadOutRef: `${transaction.txHash}#${resolvedLayout.outputIndex.toString()}`,
    stateQueueBlockOutRef,
    fraudulentHeaderHash: threadToken.fraudulentHeaderHash,
    computationThreadUnit: threadToken.unit,
    secondStepAddress: contracts.steps[1].spendingScriptAddress,
    nativeTxId: txInclusion.nativeTxId,
    verifiedWitnessSetHash,
    inputIndex: Number(resolvedLayout.inputIndex),
    outputIndex: Number(resolvedLayout.outputIndex),
  };
};
