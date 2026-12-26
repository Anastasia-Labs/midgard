import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import {
  type MidgardAddressWitness,
  type NativeTxWitnessSetCompact,
  requireInputIndex,
  requireMintRedeemerIndex,
  requireOwnMintPurpose,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  decodeMissingSignatureStep04Datum,
  encodeMissingSignatureStep04Datum,
  FraudProofComputationThreadRedeemer,
  FraudProofTokenDatum,
  FraudProofTokenMintRedeemer,
  MISSING_SIGNATURE_WITNESS_SCAN_BATCH_SIZE,
  missingSignatureFieldWalkCheckpoint,
  missingSignatureRequiredSignerIsPresent,
  type MissingSignatureStep04ResolvedState,
  MissingSignatureStep04SpendRedeemer,
  resolveMissingSignatureFieldWalkCheckpoint,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  type FaultProofTurn,
  isPrerequisiteTurn,
} from "../fault-proof-turn.js";
import {
  faultProofFieldOpening,
  publishFaultProofFieldCarriage,
  resolveFaultProofFieldPreimageCertificate,
} from "../field-opening.js";
import {
  linearFaultStepLabel,
  requireLinearFaultReferenceScript,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { type ResolvedProverSigner } from "../runtime.js";
import { completeStep, finishStep, fundStep } from "../step-completion.js";
import {
  computationThreadOutputPredicate,
  outputWithDatumAndUnitPredicate,
} from "../tx-layout.js";
import {
  type FaultProofWitnessReferenceScripts,
  witnessMintingPolicyCarriage,
} from "../witness-reference-scripts.js";
import type { ProofMaterialsAccess } from "../workflow/proof-materials-view.js";
import {
  MISSING_SIGNATURE_CATEGORY_LABEL,
  type MissingSignatureContracts,
} from "./contracts.js";
import { planMissingSignatureAddressWitnessesOpening } from "./evidence.js";
import { missingSignatureSubmitError } from "./submit-common.js";
import {
  type MissingSignatureStep04Build,
  STEP_LABEL,
  type Step04SpendLayout,
} from "./submit-missing-signature-step-04.submit-missing-signature-step04-result.js";

export const buildMissingSignatureStep04 = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  addrTxWits,
  nativeTxCompactCbor,
  witnessSetCompact,
  publishCarriage = false,
  certificateUtxo,
  referenceScriptUtxo,
  witnessReferenceScripts,
  materials,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: MissingSignatureContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  /** Complete positional address-witness list — field 7's §5.1 preimage. */
  readonly addrTxWits: readonly MidgardAddressWitness[];
  /** The accused transaction's §2.5 compact structure, as committed. */
  readonly nativeTxCompactCbor: string;
  /** That transaction's compact witness set — §2.5's other half. */
  readonly witnessSetCompact: NativeTxWitnessSetCompact;
  /** Force §8 tier-2 carriage publication (testing knob). */
  readonly publishCarriage?: boolean;
  /**
   * Pre-minted §8.6 certificate when the planner selects tier 3; otherwise
   * the one found on chain for this opening.
   */
  readonly certificateUtxo?: UTxO;
  /** §2.3: the published step-04 reference script (required; never inline). */
  readonly referenceScriptUtxo: UTxO;
  /** Required published witness reference scripts for this transaction. */
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
  /** The workflow's view of its proof-materials address, on a workflow. */
  readonly materials?: ProofMaterialsAccess;
}): Promise<FaultProofTurn<MissingSignatureStep04Build>> => {
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    family: MISSING_SIGNATURE_CATEGORY_LABEL,
    lucid,
    contracts,
    categoryId,
    stepIndex: 2,
    threadOutRef,
  });
  if (threadUtxo.datum == null) {
    throw new Error(
      `${MISSING_SIGNATURE_CATEGORY_LABEL}: thread carries no inline datum`,
    );
  }
  const decodedDatum = decodeMissingSignatureStep04Datum(threadUtxo.datum);
  if (
    decodedDatum.fraud_prover !== signer.paymentKeyHash ||
    decodedDatum.data === null
  ) {
    throw new Error(
      `${MISSING_SIGNATURE_CATEGORY_LABEL}: ${linearFaultStepLabel(MISSING_SIGNATURE_CATEGORY_LABEL, 2)} datum does not name the signer and a state`,
    );
  }
  const state = decodedDatum.data;

  // The absence fold, locally first: a validly signed witness for the accused
  // hash is no fault at all, and the validator would refuse it.
  await ledgerEd25519SignatureReady();
  if (
    missingSignatureRequiredSignerIsPresent({
      signerHash: state.missing_required_signer_hash,
      txId: state.verified_tx_id,
      addrTxWits,
    })
  ) {
    throw missingSignatureSubmitError(
      `a valid witness for the accused signer hash ${state.missing_required_signer_hash} appears in the address-witness preimage — no missing-signature fault exists.`,
    );
  }

  // The §8.8 door: plan against the thread-anchored witness-set hash,
  // publish whatever the tier demands, open.
  const planned = planMissingSignatureAddressWitnessesOpening({
    anchorSourceKind: state.source_kind,
    anchorTxId: state.verified_tx_id,
    nativeTxCompactCbor,
    addrTxWits,
    witnessSet: witnessSetCompact,
    anchorWitnessSetHash: state.verified_witness_set_hash,
    owner: signer.paymentKeyHash,
    publish: publishCarriage,
  });
  const checkpoint = resolveMissingSignatureFieldWalkCheckpoint({
    txId: state.verified_tx_id,
    itemCount: planned.itemCount,
    totalLength: planned.preimage.length,
    committedHash: state.field_walk_checkpoint_hash,
  });
  const nextItemIndex = checkpoint?.nextItemIndex ?? 0;
  const remaining = planned.itemCount - nextItemIndex;
  const willFinalize = remaining <= MISSING_SIGNATURE_WITNESS_SCAN_BATCH_SIZE;
  const nextCheckpoint = willFinalize
    ? null
    : missingSignatureFieldWalkCheckpoint({
        txId: state.verified_tx_id,
        itemCount: planned.itemCount,
        totalLength: planned.preimage.length,
        nextItemIndex:
          nextItemIndex + MISSING_SIGNATURE_WITNESS_SCAN_BATCH_SIZE,
      });
  const carriageUtxos = await publishFaultProofFieldCarriage({
    materials,
    lucid,
    signer,
    planned,
    publisherAddress: signer.proofMaterialsAddress,
    label: `${STEP_LABEL} address-witnesses`,
  });
  if (isPrerequisiteTurn(carriageUtxos)) return carriageUtxos;
  // A configured certificate, or the one found on chain for this opening.
  const certificate =
    certificateUtxo ??
    (await resolveFaultProofFieldPreimageCertificate({
      lucid,
      network: lucid.config().network!,
      planned,
      certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
    }));
  const fieldReferenceInputs = [
    ...(certificate === undefined ? [] : [certificate]),
    ...carriageUtxos,
  ];
  const computationThreadBurnCarriage = witnessMintingPolicyCarriage({
    script: contracts.computationThread.mintingScript,
    referenceUtxo: witnessReferenceScripts?.computationThreadMint,
    label: `${STEP_LABEL} computation-thread burn`,
  });
  const fraudProofMintCarriage = witnessMintingPolicyCarriage({
    script: contracts.fraudProof.mintingScript,
    referenceUtxo: witnessReferenceScripts?.fraudProofMint,
    label: `${STEP_LABEL} fraud-proof mint`,
  });
  const referenceInputs = [
    ...fieldReferenceInputs,
    requireLinearFaultReferenceScript({
      family: MISSING_SIGNATURE_CATEGORY_LABEL,
      utxo: referenceScriptUtxo,
      expectedScriptHash: contracts.steps[2].spendingScriptHash,
      stepIndex: 2,
    }),
    ...(willFinalize
      ? [
          ...computationThreadBurnCarriage.referenceInputs,
          ...fraudProofMintCarriage.referenceInputs,
        ]
      : []),
  ];

  const funding = await fundStep(lucid, {
    signer,
    excluding: carriageUtxos,
  });
  const fraudProofUnit = toUnit(
    contracts.fraudProof.policyId,
    threadToken.assetName,
  );
  const fraudProofDatum = Data.to(
    { fraud_prover: signer.paymentKeyHash },
    FraudProofTokenDatum,
  );
  const fraudProofAssets = {
    lovelace: threadUtxo.assets.lovelace ?? 0n,
    [fraudProofUnit]: 1n,
  };
  const fraudProofOutputMatches = outputWithDatumAndUnitPredicate({
    address: contracts.fraudProof.spendingScriptAddress,
    datum: fraudProofDatum,
    unit: fraudProofUnit,
  });
  let spendLayout: Step04SpendLayout | undefined;
  let computationThreadMintRedeemerIndex: bigint | undefined;

  const nextState: MissingSignatureStep04ResolvedState | null =
    nextCheckpoint === null
      ? null
      : {
          ...state,
          field_walk_checkpoint_hash: nextCheckpoint.checkpointHash,
        };
  const nextDatum =
    nextState === null
      ? null
      : encodeMissingSignatureStep04Datum({
          fraud_prover: signer.paymentKeyHash,
          data: nextState,
        });
  const nextOutputMatches =
    nextDatum === null
      ? null
      : computationThreadOutputPredicate({
          address: contracts.steps[2].spendingScriptAddress,
          datum: nextDatum,
          unit: threadToken.unit,
        });

  const spendRedeemer = ((ctx) => {
    const addrTxWitsOpening = faultProofFieldOpening({
      planned,
      // §8.7 indices are into the complete reference-input set, including the
      // step's own reference script.
      referenceInputs: ctx.referenceInputs,
      certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
      label: `${STEP_LABEL} address-witnesses`,
    });
    requireOwnSpendPurpose(ctx, threadUtxo, STEP_LABEL);
    const inputIndex = requireInputIndex(ctx, threadUtxo, STEP_LABEL);
    const layout: Step04SpendLayout = willFinalize
      ? {
          inputIndex,
          outputIndex: requireUniqueOutputIndex(
            ctx.outputs,
            fraudProofOutputMatches,
            `${STEP_LABEL} fraud-proof output`,
          ),
          fraudProofMintRedeemerIndex: requireMintRedeemerIndex(
            ctx,
            contracts.fraudProof.policyId,
            `${STEP_LABEL} fraud-proof mint`,
          ),
        }
      : {
          inputIndex,
          outputIndex: requireUniqueOutputIndex(
            ctx.outputs,
            nextOutputMatches!,
            `${STEP_LABEL} scan output`,
          ),
        };
    spendLayout = layout;
    return Data.to(
      {
        Continue: [
          willFinalize
            ? {
                Finalize: {
                  input_index: layout.inputIndex,
                  output_index: layout.outputIndex,
                  fraud_proof_mint_redeemer_index:
                    layout.fraudProofMintRedeemerIndex!,
                  addr_tx_wits_opening: addrTxWitsOpening,
                  checkpoint_cbor: checkpoint?.checkpointCbor ?? null,
                },
              }
            : {
                Scan: {
                  input_index: layout.inputIndex,
                  output_index: layout.outputIndex,
                  addr_tx_wits_opening: addrTxWitsOpening,
                  checkpoint_cbor: checkpoint?.checkpointCbor ?? null,
                },
              },
        ],
      },
      MissingSignatureStep04SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const computationThreadBurnRedeemer = ((ctx) => {
    requireOwnMintPurpose(
      ctx,
      contracts.computationThread.policyId,
      `${STEP_LABEL} computation-thread burn`,
    );
    return Data.to(
      { Success: { burning_token_asset_name: threadToken.assetName } },
      FraudProofComputationThreadRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const fraudProofMintRedeemer = ((ctx) => {
    requireOwnMintPurpose(
      ctx,
      contracts.fraudProof.policyId,
      `${STEP_LABEL} fraud-proof mint`,
    );
    const index = requireMintRedeemerIndex(
      ctx,
      contracts.computationThread.policyId,
      `${STEP_LABEL} computation-thread burn`,
    );
    computationThreadMintRedeemerIndex = index;
    return Data.to(
      {
        computation_thread_token_asset_name: threadToken.assetName,
        computation_thread_mint_redeemer_index: index,
      },
      FraudProofTokenMintRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;

  const withInputs = funding.tx.collectFrom([threadUtxo], spendRedeemer);
  const withReferences =
    referenceInputs.length === 0
      ? withInputs
      : withInputs.readFrom(referenceInputs);
  const completed = willFinalize
    ? fraudProofMintCarriage.attach(
        computationThreadBurnCarriage.attach(
          withReferences
            .mintAssets(
              { [threadToken.unit]: -1n },
              computationThreadBurnRedeemer,
            )
            .mintAssets({ [fraudProofUnit]: 1n }, fraudProofMintRedeemer)
            .pay.ToContract(
              contracts.fraudProof.spendingScriptAddress,
              { kind: "inline", value: fraudProofDatum },
              fraudProofAssets,
            ),
        ),
      )
    : withReferences.pay.ToContract(
        contracts.steps[2].spendingScriptAddress,
        { kind: "inline", value: nextDatum! },
        {
          lovelace: threadUtxo.assets.lovelace ?? 0n,
          [threadToken.unit]: 1n,
        },
      );
  const signed = await completeStep(completed, funding);
  if (
    spendLayout === undefined ||
    (willFinalize && computationThreadMintRedeemerIndex === undefined)
  ) {
    throw missingSignatureSubmitError(
      "BuildTxWithRedeemer did not resolve the step-04 layout.",
    );
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof missing-signature step-04",
        utxo: referenceScriptUtxo,
        expectedScript: contracts.steps[2].spendingScript,
      },
      {
        role: "V1 fraud-proof computation-thread minting",
        utxo: witnessReferenceScripts?.computationThreadMint,
        expectedScript: contracts.computationThread.mintingScript,
      },
      {
        role: "V1 fraud-proof token minting",
        utxo: witnessReferenceScripts?.fraudProofMint,
        expectedScript: contracts.fraudProof.mintingScript,
      },
    ],
  });

  const common = {
    transaction,
    walletSource: signer.source,
    proverAddress: signer.address,
    fraudProver: signer.paymentKeyHash,
    threadOutRef,
    fraudulentHeaderHash: threadToken.fraudulentHeaderHash,
    computationThreadUnit: threadToken.unit,
    inputIndex: Number(spendLayout.inputIndex),
    outputIndex: Number(spendLayout.outputIndex),
  };
  if (!willFinalize) {
    return {
      ...common,
      kind: "advanced",
      nextThreadOutRef: `${transaction.txHash}#${spendLayout.outputIndex.toString()}`,
      nextItemIndex: nextCheckpoint!.nextItemIndex,
      checkpointCbor: nextCheckpoint!.checkpointCbor,
      checkpointHash: nextCheckpoint!.checkpointHash,
    };
  }
  return {
    ...common,
    kind: "proven",
    fraudProofPolicyId: contracts.fraudProof.policyId,
    fraudProofUnit,
    fraudProofOutRef: `${transaction.txHash}#${spendLayout.outputIndex.toString()}`,
    fraudProofMintRedeemerIndex: Number(
      spendLayout.fraudProofMintRedeemerIndex!,
    ),
    computationThreadMintRedeemerIndex: Number(
      computationThreadMintRedeemerIndex!,
    ),
  };
};
