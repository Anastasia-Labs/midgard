import { asDataType } from "@al-ft/midgard-core/lucid-data";
import {
  type NativeTxWitnessSetCompact,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  type FieldOpening,
  MIDGARD_FIELD_INDEX,
  NativeScriptInvalidStep04DatumSchema,
  NativeScriptInvalidStep04SpendRedeemerSchema,
  NativeScriptInvalidStep05DatumSchema,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";

import { isPrerequisiteTurn } from "../fault-proof-turn.js";
import { planFaultProofFieldOpening } from "../field-opening.plan-fault-proof-field-opening.js";
import {
  faultProofFieldOpening,
  publishFaultProofFieldCarriage,
} from "../field-opening.publish-fault-proof-field-carriage.js";
import {
  linearFaultStepLabel,
  requireLinearFaultReferenceScript,
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { buildLinearFaultContinue } from "../linear-fault-submit.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import type { ProofMaterialsAccess } from "../workflow/proof-materials-view.js";
import {
  NATIVE_SCRIPT_INVALID_CATEGORY_LABEL as FAMILY,
  type NativeScriptInvalidContracts,
} from "./contracts.js";
import {
  NATIVE_SCRIPT_INVALID_SIGNER_FINALIZE_BATCH,
  NATIVE_SCRIPT_INVALID_SIGNER_RESUME_BATCH,
  nativeScriptInvalidSignerScanState,
  resolveNativeScriptInvalidSignerCheckpoint,
} from "./evidence-machine.native-script-invalid-signer-set.js";

type State = NonNullable<
  Data.Static<typeof NativeScriptInvalidStep04DatumSchema>["data"]
>;
type Step04Datum = Data.Static<typeof NativeScriptInvalidStep04DatumSchema>;
const Step04Datum = asDataType<Step04Datum>(
  NativeScriptInvalidStep04DatumSchema,
);
type Step05Datum = Data.Static<typeof NativeScriptInvalidStep05DatumSchema>;
const Step05Datum = asDataType<Step05Datum>(
  NativeScriptInvalidStep05DatumSchema,
);
type Redeemer = Data.Static<
  typeof NativeScriptInvalidStep04SpendRedeemerSchema
>;
const Redeemer = asDataType<Redeemer>(
  NativeScriptInvalidStep04SpendRedeemerSchema,
);

export const buildNativeScriptInvalidStep04 = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  nativeTxCompactCbor,
  witnessSet,
  addressWitnessItems,
  publishCarriage = false,
  publishedCarriageUtxos,
  certificateUtxo,
  referenceScriptUtxo,
  materials,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: NativeScriptInvalidContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly nativeTxCompactCbor: string;
  readonly witnessSet: NativeTxWitnessSetCompact;
  readonly addressWitnessItems: readonly Uint8Array[];
  readonly publishCarriage?: boolean;
  readonly publishedCarriageUtxos?: readonly UTxO[];
  readonly certificateUtxo?: UTxO;
  readonly referenceScriptUtxo: UTxO;
  /** The workflow's view of its proof-materials address, on a workflow. */
  readonly materials?: ProofMaterialsAccess;
}) => {
  const stepIndex = 3;
  const label = linearFaultStepLabel(FAMILY, stepIndex);
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    lucid,
    contracts,
    categoryId,
    family: FAMILY,
    stepIndex,
    threadOutRef,
  });
  const state = requireLinearFaultStepState<State>({
    threadUtxo,
    signer,
    schema: Step04Datum,
    family: FAMILY,
    stepIndex,
  });
  const planned = planFaultProofFieldOpening({
    anchorSourceKind: state.subject.source_kind === 1n ? 1n : 0n,
    fieldIndex: MIDGARD_FIELD_INDEX.addressWitnesses,
    anchorTxId: state.bad_tx_id,
    nativeTxCompactCbor,
    itemCbors: addressWitnessItems,
    owner: signer.paymentKeyHash,
    publish: publishCarriage,
    witnessSet,
    anchorWitnessSetHash: state.bad_tx_witness_set_hash,
    label: `${label} field 7`,
  });
  const current = resolveNativeScriptInvalidSignerCheckpoint({
    txId: state.bad_tx_id,
    itemCount: addressWitnessItems.length,
    totalLength: planned.preimage.length,
    committedHash: state.signer_checkpoint_hash,
  });
  if (current === null) {
    throw new Error(`${label}: signer checkpoint is missing`);
  }
  const remainingItems = addressWitnessItems.length - current.nextItemIndex;
  const batchSize =
    remainingItems <= NATIVE_SCRIPT_INVALID_SIGNER_FINALIZE_BATCH
      ? remainingItems
      : NATIVE_SCRIPT_INVALID_SIGNER_RESUME_BATCH;
  const next = nativeScriptInvalidSignerScanState({
    verifySignatures: state.subject.direction === 1n,
    txId: state.bad_tx_id,
    addressWitnessItems,
    totalLength: planned.preimage.length,
    committedCheckpointHash: state.signer_checkpoint_hash,
    batchSize,
  });
  const itemBudget = batchSize;
  signer.selectWallet(lucid);
  const carriageUtxos =
    publishedCarriageUtxos ??
    (await publishFaultProofFieldCarriage({
      materials,
      lucid,
      signer,
      planned,
      publisherAddress: signer.proofMaterialsAddress,
      label: `${label} field 7`,
    }));
  if (isPrerequisiteTurn(carriageUtxos)) return carriageUtxos;
  const stepReference = requireLinearFaultReferenceScript({
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[stepIndex].spendingScriptHash,
    family: FAMILY,
    stepIndex,
  });
  const nextDatum = next.complete
    ? Data.to(
        {
          fraud_prover: signer.paymentKeyHash,
          data: {
            subject: state.subject,
            bad_tx_id: state.bad_tx_id,
            item_commitment: state.item_commitment,
            validity_interval_start: state.validity_interval_start,
            validity_interval_end: state.validity_interval_end,
            signer_count: next.signerCount,
            signer_peaks: [...next.signerPeaks],
            total_length: 0n,
            cursor: 0n,
            stack_root: "",
            stack_depth: 0n,
            pending: null,
          },
        },
        Step05Datum,
      )
    : Data.to(
        {
          fraud_prover: signer.paymentKeyHash,
          data: {
            ...state,
            signer_checkpoint_hash: next.checkpointHash,
            previous_signer_hash: next.previousSignerHash,
            signer_count: next.signerCount,
            signer_peaks: [...next.signerPeaks],
          },
        },
        Step04Datum,
      );
  const nextStepIndex = next.complete ? 4 : 3;
  const outputMatches = computationThreadOutputPredicate({
    address: contracts.steps[nextStepIndex].spendingScriptAddress,
    datum: nextDatum,
    unit: threadToken.unit,
  });
  let outputIndex: bigint | undefined;
  const redeemer = ((ctx) => {
    const opening: FieldOpening = faultProofFieldOpening({
      planned,
      referenceInputs: ctx.referenceInputs,
      certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
      label: `${label} field 7`,
    });
    requireOwnSpendPurpose(ctx, threadUtxo, label);
    const inputIndex = requireInputIndex(ctx, threadUtxo, label);
    outputIndex = requireUniqueOutputIndex(ctx.outputs, outputMatches, label);
    return Data.to(
      {
        Continue: [
          next.complete
            ? {
                FinalizeSignerScan: {
                  input_index: inputIndex,
                  output_index: outputIndex,
                  addr_tx_wits_opening: opening,
                  checkpoint_bytes: current.checkpointCbor,
                  item_budget: BigInt(itemBudget),
                },
              }
            : {
                ResumeSignerScan: {
                  input_index: inputIndex,
                  output_index: outputIndex,
                  addr_tx_wits_opening: opening,
                  checkpoint_bytes: current.checkpointCbor,
                  item_budget: BigInt(itemBudget),
                },
              },
        ],
      },
      Redeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const transaction = await buildLinearFaultContinue({
    lucid,
    signer,
    threadUtxo,
    threadUnit: threadToken.unit,
    stepReference,
    stepScript: contracts.steps[stepIndex].spendingScript,
    stepRole: label,
    nextAddress: contracts.steps[nextStepIndex].spendingScriptAddress,
    nextDatum,
    redeemer,
    carriageUtxos,
    extraReferenceInputs:
      certificateUtxo === undefined ? [] : [certificateUtxo],
  });
  if (outputIndex === undefined) throw new Error(`${label}: unresolved layout`);
  return {
    transaction,
    action: next.complete ? "FinalizeSignerScan" : "ResumeSignerScan",
    nextThreadOutRef: `${transaction.txHash}#${outputIndex.toString()}`,
    checkpointBytes: next.checkpointBytes,
    checkpointHash: next.checkpointHash,
    signerCount: next.signerCount,
    signerPeaks: next.signerPeaks,
    carriageTier: planned.plan.tier,
  } as const;
};
