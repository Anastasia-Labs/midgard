import {
  InputSetUniquenessStep04DatumSchema,
  InputSetUniquenessStep04FullSpendRedeemerSchema,
  MIDGARD_FIELD_INDEX,
  PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION,
} from "@al-ft/midgard-sdk/fraud-proof";
import type { LucidEvolution, UTxO } from "@lucid-evolution/lucid";

import { isPrerequisiteTurn } from "../fault-proof-turn.js";
import {
  type FaultProofFieldOpeningPlan,
  planFaultProofFieldOpening,
} from "../field-opening.plan-fault-proof-field-opening.js";
import {
  faultProofFieldCarriage,
  publishFaultProofFieldCarriage,
} from "../field-opening.publish-fault-proof-field-carriage.js";
import {
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { buildLinearFaultFinalize } from "../linear-fault-finalize.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { uniqueUtxos } from "../tx-layout.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import type { ProofMaterialsAccess } from "../workflow/proof-materials-view.js";
import {
  INPUT_SET_UNIQUENESS_CATEGORY_LABEL,
  type InputSetUniquenessContracts,
} from "./contracts.js";
import {
  inputSetPairItemsAreDistinct,
  type InputSetUniqueScanState,
  requireAuthenticInputSetUniqueScanState,
} from "./wrongful-rejection.js";

/**
 * `input-set-uniqueness` step-04 Arm 2 (`ItemDistinct`): finalizes a forced
 * `DuplicateInput` wrongful-rejection thread in O(1) directly from any
 * authentic scan state (including cursor 0) by opening the two accused
 * in-range input coordinates `(f1, i1)` and `(f2, i2)` and proving their
 * canonical §5.3 items are byte-unequal.
 */
export const buildInputSetUniquenessStep04ItemDistinct = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  nativeTxCompactCbor,
  spendInputItemCbors,
  referenceInputItemCbors,
  publishedSpendCarriageUtxos,
  publishedReferenceCarriageUtxos,
  spendCertificateUtxo,
  referenceCertificateUtxo,
  referenceScriptUtxo,
  witnessReferenceScripts,
  materials,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: InputSetUniquenessContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly nativeTxCompactCbor: string;
  readonly spendInputItemCbors: readonly string[];
  readonly referenceInputItemCbors: readonly string[];
  readonly publishedSpendCarriageUtxos?: readonly UTxO[];
  readonly publishedReferenceCarriageUtxos?: readonly UTxO[];
  readonly spendCertificateUtxo?: UTxO;
  readonly referenceCertificateUtxo?: UTxO;
  readonly referenceScriptUtxo: UTxO;
  readonly witnessReferenceScripts: FaultProofWitnessReferenceScripts;
  /** The workflow's view of its proof-materials address, on a workflow. */
  readonly materials?: ProofMaterialsAccess;
}) => {
  const stepIndex = 3 as const;
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    family: INPUT_SET_UNIQUENESS_CATEGORY_LABEL,
    lucid,
    contracts,
    categoryId,
    stepIndex,
    threadOutRef,
  });
  const state = requireLinearFaultStepState<InputSetUniqueScanState>({
    family: INPUT_SET_UNIQUENESS_CATEGORY_LABEL,
    threadUtxo,
    signer,
    schema: InputSetUniquenessStep04DatumSchema as never,
    stepIndex,
  });
  requireAuthenticInputSetUniqueScanState(state);
  if (
    state.bound.subject.direction !== PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION
  ) {
    throw new Error(
      "input-set-uniqueness: ItemDistinct requires a wrongful-rejection subject",
    );
  }
  if (
    state.spend_count !== BigInt(spendInputItemCbors.length) ||
    state.reference_count !== BigInt(referenceInputItemCbors.length)
  ) {
    throw new Error("input-set-uniqueness: input counts changed");
  }
  if (
    !inputSetPairItemsAreDistinct({
      bound: state.bound,
      spendInputItemCbors,
      referenceInputItemCbors,
    })
  ) {
    throw new Error(
      "input-set-uniqueness: accused coordinates are not distinct in-range items",
    );
  }

  const f1 = state.bound.first_field_index;
  const f2 = state.bound.second_field_index;
  const planField = (
    fieldIndex: number,
    items: readonly string[],
  ): FaultProofFieldOpeningPlan =>
    planFaultProofFieldOpening({
      anchorSourceKind: state.bound.subject.source_kind === 1n ? 1n : 0n,
      fieldIndex,
      anchorTxId: state.bound.subject.transaction_id,
      nativeTxCompactCbor,
      itemCbors: items.map((value) => Buffer.from(value, "hex")),
      owner: signer.paymentKeyHash,
      label: "input-set-uniqueness step-04 item-distinct",
    });
  const spendPlan =
    f1 === 0n || f2 === 0n
      ? planField(MIDGARD_FIELD_INDEX.spendInputs, spendInputItemCbors)
      : undefined;
  const referencePlan =
    f1 === 1n || f2 === 1n
      ? planField(MIDGARD_FIELD_INDEX.referenceInputs, referenceInputItemCbors)
      : undefined;

  const resolve = async (
    planned: FaultProofFieldOpeningPlan | undefined,
    supplied: readonly UTxO[] | undefined,
    certificate: UTxO | undefined,
    fieldLabel: string,
  ) => {
    if (planned === undefined) return [] as readonly UTxO[];
    const publications =
      supplied ??
      (await publishFaultProofFieldCarriage({
        materials,
        lucid,
        signer,
        planned,
        publisherAddress: signer.proofMaterialsAddress,
        label: `input-set-uniqueness step-04 item-distinct ${fieldLabel}`,
      }));
    if (isPrerequisiteTurn(publications)) return publications;
    if (planned.plan.tier === "Certified" && certificate === undefined) {
      throw new Error(
        `input-set-uniqueness: step-04 item-distinct ${fieldLabel} requires its field-preimage certificate`,
      );
    }
    return [
      ...publications,
      ...(certificate === undefined ? [] : [certificate]),
    ];
  };
  const spendCarriage = await resolve(
    spendPlan,
    publishedSpendCarriageUtxos,
    spendCertificateUtxo,
    "spend",
  );
  if (isPrerequisiteTurn(spendCarriage)) return spendCarriage;
  const referenceCarriage = await resolve(
    referencePlan,
    publishedReferenceCarriageUtxos,
    referenceCertificateUtxo,
    "reference",
  );
  if (isPrerequisiteTurn(referenceCarriage)) return referenceCarriage;
  const carriageUtxos = uniqueUtxos([...spendCarriage, ...referenceCarriage]);

  return await buildLinearFaultFinalize({
    lucid,
    family: "input-set-uniqueness",
    stepIndex,
    step: contracts.steps[stepIndex],
    computationThread: contracts.computationThread,
    fraudProof: contracts.fraudProof,
    signer,
    threadUtxo,
    threadToken,
    spendRedeemerSchema: InputSetUniquenessStep04FullSpendRedeemerSchema,
    carriageUtxos,
    buildFamilyArgs: (
      { inputIndex, outputIndex, fraudProofMintRedeemerIndex },
      ctx,
    ) => {
      const carriageForField = (fieldIndex: bigint, label: string) => {
        const planned = fieldIndex === 0n ? spendPlan : referencePlan;
        if (planned === undefined) {
          throw new Error(
            `input-set-uniqueness: missing planned carriage for field ${fieldIndex.toString()}`,
          );
        }
        return faultProofFieldCarriage({
          planned,
          referenceInputs: ctx.referenceInputs,
          certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
          label,
        });
      };
      return {
        ItemDistinct: {
          input_index: inputIndex,
          output_index: outputIndex,
          fraud_proof_mint_redeemer_index: fraudProofMintRedeemerIndex,
          native_tx_compact_cbor: nativeTxCompactCbor,
          field1_carriage: carriageForField(
            f1,
            "input-set-uniqueness step-04 item-distinct field1",
          ),
          field2_carriage: carriageForField(
            f2,
            "input-set-uniqueness step-04 item-distinct field2",
          ),
        },
      };
    },
    referenceScriptUtxo,
    witnessReferenceScripts,
  });
};
