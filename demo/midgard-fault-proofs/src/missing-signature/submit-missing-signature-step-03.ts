/**
 * `missing-signature` step-03 submitter.
 *
 * The lift: hands the validator the verification-key preimage of the accused
 * signer hash (`get_verification_key_hash(vkey) == hash`, blake2b-224 on raw
 * bytes) and forwards the anchor. The one check the validator makes is made
 * locally first with the exact twin, so a wrong preimage — the
 * `UnknownVkeyPreimage` corner's tell — is refused before anything is paid
 * for. Pure computation on-chain: no reference inputs beyond the optional
 * step script, no withdrawal, no opening.
 */
import {
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  MissingSignatureStep03Datum,
  MissingSignatureStep03SpendRedeemer,
  type MissingSignatureStep03State,
  MissingSignatureStep04Datum,
  type MissingSignatureStep04State,
  missingSignatureVkeyHash,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  requireLinearFaultReferenceScript,
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { type ResolvedProverSigner } from "../runtime.js";
import { completeStep, fundStep } from "../step-completion.js";
import { finishStep } from "../step-completion.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import { workflowReferenceScript } from "../workflow/transaction-boundary.js";
import { type LocallyEvaluatedTransaction } from "../workflow/transaction-boundary.js";
import {
  MISSING_SIGNATURE_CATEGORY_LABEL,
  type MissingSignatureContracts,
} from "./contracts.js";
import {
  missingSignatureStepLabel,
  missingSignatureSubmitError,
} from "./submit-common.js";

const STEP_LABEL = missingSignatureStepLabel(2);

export type MissingSignatureStep03Build = {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly walletSource: string;
  readonly proverAddress: string;
  readonly fraudProver: string;
  readonly threadOutRef: string;
  readonly nextThreadOutRef: string;
  readonly fraudulentHeaderHash: string;
  readonly computationThreadUnit: string;
  readonly fourthStepAddress: string;
  readonly missingRequiredSignerVkey: string;
  readonly inputIndex: number;
  readonly outputIndex: number;
};

export const buildMissingSignatureStep03 = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  missingRequiredSignerVkey,
  referenceScriptUtxo,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: MissingSignatureContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  /** The resolved 32-byte verification key, hex. */
  readonly missingRequiredSignerVkey: string;
  /** §2.3: the published step-03 reference script (required; never inline). */
  readonly referenceScriptUtxo: UTxO;
}): Promise<MissingSignatureStep03Build> => {
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    family: MISSING_SIGNATURE_CATEGORY_LABEL,
    lucid,
    contracts,
    categoryId,
    stepIndex: 2,
    threadOutRef,
  });
  const state: MissingSignatureStep03State = requireLinearFaultStepState({
    family: MISSING_SIGNATURE_CATEGORY_LABEL,
    threadUtxo,
    signer,
    schema: MissingSignatureStep03Datum,
    stepIndex: 2,
  });

  const vkey = missingRequiredSignerVkey.toLowerCase();
  const derivedHash = missingSignatureVkeyHash(vkey);
  if (derivedHash !== state.missing_required_signer_hash) {
    throw missingSignatureSubmitError(
      `supplied verification key hashes to ${derivedHash}, not the thread's accused required signer ${state.missing_required_signer_hash} — no known preimage means this finding is the UnknownVkeyPreimage corner, which this family cannot prove.`,
    );
  }

  const funding = await fundStep(lucid, { signer });
  const step04State: MissingSignatureStep04State = {
    missing_required_signer_vkey: vkey,
    verified_tx_id: state.verified_tx_id,
    verified_witness_set_hash: state.verified_witness_set_hash,
    field_walk_checkpoint_hash: "",
  };
  const step04Datum = Data.to(
    { fraud_prover: signer.paymentKeyHash, data: step04State },
    MissingSignatureStep04Datum,
  );
  const step04OutputMatches = computationThreadOutputPredicate({
    address: contracts.steps[3].spendingScriptAddress,
    datum: step04Datum,
    unit: threadToken.unit,
  });
  let resolvedLayout:
    | { readonly inputIndex: bigint; readonly outputIndex: bigint }
    | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, STEP_LABEL);
    const layout = {
      inputIndex: requireInputIndex(ctx, threadUtxo, STEP_LABEL),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        step04OutputMatches,
        `${STEP_LABEL} output`,
      ),
    };
    resolvedLayout = layout;
    return Data.to(
      {
        Continue: [
          {
            input_index: layout.inputIndex,
            output_index: layout.outputIndex,
            missing_required_signer_vkey: vkey,
          },
        ],
      },
      MissingSignatureStep03SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const threadAssets = {
    lovelace: threadUtxo.assets.lovelace ?? 0n,
    [threadToken.unit]: 1n,
  };

  const base = funding.tx
    .collectFrom([threadUtxo], redeemer)
    .pay.ToContract(
      contracts.steps[3].spendingScriptAddress,
      { kind: "inline", value: step04Datum },
      threadAssets,
    )
    .readFrom([
      requireLinearFaultReferenceScript({
        family: MISSING_SIGNATURE_CATEGORY_LABEL,
        utxo: referenceScriptUtxo,
        expectedScriptHash: contracts.steps[2].spendingScriptHash,
        stepIndex: 2,
      }),
    ]);

  const signed = await completeStep(base, funding);
  if (resolvedLayout === undefined) {
    throw missingSignatureSubmitError(
      "BuildTxWithRedeemer did not resolve the step-03 layout.",
    );
  }
  const transaction = finishStep(signed, {
    referenceScripts: [
      workflowReferenceScript({
        role: "V1 fraud-proof missing-signature step-03",
        utxo: referenceScriptUtxo,
        expectedScript: contracts.steps[2].spendingScript,
      }),
    ],
  });

  return {
    transaction,
    walletSource: signer.source,
    proverAddress: signer.address,
    fraudProver: signer.paymentKeyHash,
    threadOutRef,
    nextThreadOutRef: `${transaction.txHash}#${resolvedLayout.outputIndex.toString()}`,
    fraudulentHeaderHash: threadToken.fraudulentHeaderHash,
    computationThreadUnit: threadToken.unit,
    fourthStepAddress: contracts.steps[3].spendingScriptAddress,
    missingRequiredSignerVkey: vkey,
    inputIndex: Number(resolvedLayout.inputIndex),
    outputIndex: Number(resolvedLayout.outputIndex),
  };
};
