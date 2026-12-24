import {
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  InputSetUniquenessStep04DatumSchema,
  InputSetUniquenessStep04SpendRedeemerSchema,
  MIDGARD_FIELD_INDEX,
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
  faultProofFieldCarriage,
  publishFaultProofFieldCarriage,
} from "../field-opening.publish-fault-proof-field-carriage.js";
import {
  requireLinearFaultReferenceScript,
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { buildLinearFaultFinalize } from "../linear-fault-finalize.js";
import { buildLinearFaultContinue } from "../linear-fault-submit.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { computationThreadOutputPredicate, uniqueUtxos } from "../tx-layout.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import type { ProofMaterialsAccess } from "../workflow/proof-materials-view.js";
import {
  INPUT_SET_UNIQUENESS_CATEGORY_LABEL,
  type InputSetUniquenessContracts,
} from "./contracts.js";
import {
  advanceInputSetUniqueScan,
  inputSetPairNamesNoDuplicate,
  inputSetsAreStrictlyIncreasingAndDisjoint,
  inputSetUniquenessCheckpoint,
  type InputSetUniqueScanState,
  requireAuthenticInputSetUniqueScanState,
} from "./wrongful-rejection.js";

export { buildInputSetUniquenessStep04ItemDistinct } from "./submit-input-set-uniqueness-step-04-item-distinct.js";

export const buildInputSetUniquenessStep04Advance = async ({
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
    state.next_expected_script_hash !== contracts.steps[3].spendingScriptHash
  ) {
    throw new Error("input-set-uniqueness: wrong next expected script");
  }
  if (
    state.spend_count !== BigInt(spendInputItemCbors.length) ||
    state.reference_count !== BigInt(referenceInputItemCbors.length)
  ) {
    throw new Error("input-set-uniqueness: input counts changed");
  }
  const stepped = advanceInputSetUniqueScan({
    spendInputItemCbors,
    referenceInputItemCbors,
    spendCursor: state.spend_cursor,
    referenceCursor: state.reference_cursor,
    previousItem: state.previous_item,
  });
  const plan = (fieldIndex: number, items: readonly string[]) =>
    planFaultProofFieldOpening({
      anchorSourceKind: state.bound.subject.source_kind === 1n ? 1n : 0n,
      fieldIndex,
      anchorTxId: state.bound.subject.transaction_id,
      nativeTxCompactCbor,
      itemCbors: items.map((value) => Buffer.from(value, "hex")),
      owner: signer.paymentKeyHash,
      label: "input-set-uniqueness step-04",
    });
  const spendPlan = plan(MIDGARD_FIELD_INDEX.spendInputs, spendInputItemCbors);
  const referencePlan = plan(
    MIDGARD_FIELD_INDEX.referenceInputs,
    referenceInputItemCbors,
  );
  const resolve = async (
    planned: typeof spendPlan,
    supplied: readonly UTxO[] | undefined,
    certificate: UTxO | undefined,
  ) => {
    const publications =
      supplied ??
      (await publishFaultProofFieldCarriage({
        materials,
        lucid,
        signer,
        planned,
        publisherAddress: signer.proofMaterialsAddress,
        label: "input-set-uniqueness step-04 field",
      }));
    if (isPrerequisiteTurn(publications)) return publications;
    return [
      ...publications,
      ...(certificate === undefined ? [] : [certificate]),
    ];
  };
  const spendCarriage = await resolve(
    spendPlan,
    publishedSpendCarriageUtxos,
    spendCertificateUtxo,
  );
  if (isPrerequisiteTurn(spendCarriage)) return spendCarriage;
  const referenceCarriage = await resolve(
    referencePlan,
    publishedReferenceCarriageUtxos,
    referenceCertificateUtxo,
  );
  if (isPrerequisiteTurn(referenceCarriage)) return referenceCarriage;
  const carriageUtxos = uniqueUtxos([...spendCarriage, ...referenceCarriage]);
  const nextPartial = {
    ...state,
    spend_cursor: stepped.spendCursor,
    reference_cursor: stepped.referenceCursor,
    previous_item: stepped.previousItem,
  };
  const nextState: InputSetUniqueScanState = {
    ...nextPartial,
    checkpoint_hash: inputSetUniquenessCheckpoint({
      bound: state.bound,
      spendCount: state.spend_count,
      referenceCount: state.reference_count,
      spendCursor: nextPartial.spend_cursor,
      referenceCursor: nextPartial.reference_cursor,
      previousItem: nextPartial.previous_item,
      nextExpectedScriptHash: contracts.steps[3].spendingScriptHash,
    }),
  };
  const nextDatum = Data.to(
    { fraud_prover: signer.paymentKeyHash, data: nextState } as never,
    InputSetUniquenessStep04DatumSchema as never,
  );
  const outputMatches = computationThreadOutputPredicate({
    address: contracts.steps[3].spendingScriptAddress,
    datum: nextDatum,
    unit: threadToken.unit,
  });
  const stepReference = requireLinearFaultReferenceScript({
    family: INPUT_SET_UNIQUENESS_CATEGORY_LABEL,
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[stepIndex].spendingScriptHash,
    stepIndex,
  });
  let outputIndex: bigint | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, "input-set-uniqueness step-04");
    const inputIndex = requireInputIndex(
      ctx,
      threadUtxo,
      "input-set-uniqueness step-04",
    );
    outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      outputMatches,
      "input-set-uniqueness step-04",
    );
    return Data.to(
      {
        Continue: [
          {
            Advance: {
              input_index: inputIndex,
              output_index: outputIndex,
              native_tx_compact_cbor: nativeTxCompactCbor,
              spend_inputs_carriage: faultProofFieldCarriage({
                planned: spendPlan,
                referenceInputs: ctx.referenceInputs,
                certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
                label: "input-set-uniqueness step-04 spend",
              }),
              reference_inputs_carriage: faultProofFieldCarriage({
                planned: referencePlan,
                referenceInputs: ctx.referenceInputs,
                certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
                label: "input-set-uniqueness step-04 reference",
              }),
            },
          },
        ],
      } as never,
      InputSetUniquenessStep04SpendRedeemerSchema as never,
    );
  }) satisfies BuildTxWithRedeemer;
  const transaction = await buildLinearFaultContinue({
    lucid,
    signer,
    threadUtxo,
    threadUnit: threadToken.unit,
    stepReference,
    stepScript: contracts.steps[stepIndex].spendingScript,
    stepRole: "input-set-uniqueness step-04",
    nextAddress: contracts.steps[3].spendingScriptAddress,
    nextDatum,
    redeemer,
    carriageUtxos,
  });
  if (outputIndex === undefined)
    throw new Error("input-set-uniqueness: unresolved layout");
  return Object.freeze({
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${outputIndex.toString()}`,
    state: nextState,
  });
};

export const buildInputSetUniquenessStep04Finalize = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  spendInputItemCbors,
  referenceInputItemCbors,
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: InputSetUniquenessContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly spendInputItemCbors: readonly string[];
  readonly referenceInputItemCbors: readonly string[];
  readonly referenceScriptUtxo: UTxO;
  readonly witnessReferenceScripts: FaultProofWitnessReferenceScripts;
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
  const pairNamesNoDuplicate = inputSetPairNamesNoDuplicate({
    bound: state.bound,
    spendCount: state.spend_count,
    referenceCount: state.reference_count,
  });
  if (
    !pairNamesNoDuplicate &&
    (state.spend_cursor !== state.spend_count ||
      state.reference_cursor !== state.reference_count ||
      !inputSetsAreStrictlyIncreasingAndDisjoint({
        spendInputItemCbors,
        referenceInputItemCbors,
      }))
  ) {
    throw new Error("input-set-uniqueness: complete unique scan is absent");
  }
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
    spendRedeemerSchema: InputSetUniquenessStep04SpendRedeemerSchema,
    buildFamilyArgs: ({
      inputIndex,
      outputIndex,
      fraudProofMintRedeemerIndex,
    }) => ({
      Finalize: {
        input_index: inputIndex,
        output_index: outputIndex,
        fraud_proof_mint_redeemer_index: fraudProofMintRedeemerIndex,
      },
    }),
    referenceScriptUtxo,
    witnessReferenceScripts,
  });
};
