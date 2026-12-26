/** Authenticate all nine field lengths and finalize a strict min-fee fault. */
import {
  encodeMidgardNativeTxProofFieldLengths,
  encodeMidgardNativeTxWitnessSetCompact,
} from "@al-ft/midgard-core";
import {
  type FieldCarriage,
  type NativeTxWitnessSetCompact,
  requireInputIndex,
  requireMintRedeemerIndex,
  requireOwnMintPurpose,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  FraudProofComputationThreadRedeemer,
  FraudProofTokenDatum,
  FraudProofTokenMintRedeemer,
  hasMinFeeViolation,
  type MinFeeStep02Args,
  MinFeeStep02Datum,
  MinFeeStep02SpendRedeemer,
  type MinFeeStep02State,
  minFeeTerminalContradiction,
  minimumFeeFromProofSource,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";

import { type FaultProofTurn, isPrerequisiteTurn } from "./fault-proof-turn.js";
import { type FaultProofFieldOpeningPlan } from "./field-opening.plan-fault-proof-field-opening.js";
import { publishFaultProofFieldCarriage } from "./field-opening.publish-fault-proof-field-carriage.js";
import {
  requireLinearFaultReferenceScript,
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "./linear-fault-family.js";
import {
  filterMinFeeRawPublicationUtxos,
  minFeeFieldCarriage,
  planMinFeeFieldOpenings,
} from "./min-fee/field-planning.js";
import {
  MIN_FEE_CATEGORY_LABEL,
  type MinFeeContracts,
} from "./min-fee-contracts.js";
import { minFeeStepLabel, minFeeSubmitError } from "./min-fee-submit-common.js";
import { type ResolvedProverSigner } from "./runtime.js";
import { completeStep, finishStep, fundStep } from "./step-completion.js";
import { outputWithDatumAndUnitPredicate, uniqueUtxos } from "./tx-layout.js";
import {
  type FaultProofWitnessReferenceScripts,
  witnessMintingPolicyCarriage,
} from "./witness-reference-scripts.js";
import type { ProofMaterialsAccess } from "./workflow/proof-materials-view.js";
import { type LocallyEvaluatedTransaction } from "./workflow/transaction-boundary.js";

const STEP_LABEL = minFeeStepLabel(1);
const FIELD_COUNT = 9;

export type MinFeeFieldItemCbors = readonly [
  readonly Uint8Array[],
  readonly Uint8Array[],
  readonly Uint8Array[],
  readonly Uint8Array[],
  readonly Uint8Array[],
  readonly Uint8Array[],
  readonly Uint8Array[],
  readonly Uint8Array[],
  readonly Uint8Array[],
];

const witnessSetCore = (witnessSet: NativeTxWitnessSetCompact) => ({
  addrTxWitsHash: Buffer.from(witnessSet.addr_tx_wits_hash, "hex"),
  scriptTxWitsHash: Buffer.from(witnessSet.script_tx_wits_hash, "hex"),
  redeemerTxWitsHash: Buffer.from(witnessSet.redeemer_tx_wits_hash, "hex"),
});

const planFields = ({
  state,
  nativeTxCompactCbor,
  witnessSet,
  fieldItemCbors,
  signer,
  publishCarriages,
}: {
  readonly state: MinFeeStep02State;
  readonly nativeTxCompactCbor: string;
  readonly witnessSet: NativeTxWitnessSetCompact;
  readonly fieldItemCbors: MinFeeFieldItemCbors;
  readonly signer: ResolvedProverSigner;
  readonly publishCarriages: boolean;
}): readonly FaultProofFieldOpeningPlan[] =>
  planMinFeeFieldOpenings({
    anchorSourceKind: state.subject.source_kind === 1n ? 1n : 0n,
    anchorTxId: state.bad_tx_id,
    anchorWitnessSetHash: state.bad_tx.witness_set_hash,
    nativeTxCompactCbor,
    witnessSet,
    fieldItemCbors,
    owner: signer.paymentKeyHash,
    publishCarriages,
    labelPrefix: STEP_LABEL,
  });

export type MinFeeStep02Build = {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly fraudProofOutRef: string;
  readonly fraudProofUnit: string;
  readonly computationThreadUnit: string;
  readonly fraudulentHeaderHash: string;
  readonly canonicalTxSize: bigint;
  readonly minimumFee: bigint;
  readonly fee: bigint;
  readonly fieldPreimageLengths: readonly number[];
  readonly fieldCarriageTiers: readonly string[];
  readonly inputIndex: number;
  readonly outputIndex: number;
};

export const buildMinFeeStep02 = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  nativeTxCompactCbor,
  witnessSet,
  fieldItemCbors,
  referenceScriptUtxo,
  witnessReferenceScripts,
  certificateUtxos = [],
  existingPublicationUtxos = [],
  publishMissingCarriages = true,
  publishCarriages = false,
  unsafeSkipLocalViolationCheckForTest = false,
  materials,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: MinFeeContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly nativeTxCompactCbor: string;
  readonly witnessSet: NativeTxWitnessSetCompact;
  readonly fieldItemCbors: MinFeeFieldItemCbors;
  /** Mandatory: min-fee validators are reference-script-only. */
  readonly referenceScriptUtxo: UTxO;
  /** Required published witness reference scripts for this transaction. */
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
  /** Existing §8.6 certificates, needed only when a field selects tier 3. */
  readonly certificateUtxos?: readonly UTxO[];
  /** Existing authenticated tier-2/tier-3 publication outputs. */
  readonly existingPublicationUtxos?: readonly UTxO[];
  /**
   * Compatibility path for direct/manual callers. Production resumable
   * workflows set this false and journal every prerequisite publication.
   */
  readonly publishMissingCarriages?: boolean;
  /** Force publication of otherwise-inline fields to reduce redeemer size. */
  readonly publishCarriages?: boolean;
  /** Emulator negative only: submit an honest boundary to the real validator. */
  readonly unsafeSkipLocalViolationCheckForTest?: boolean;
  /** The workflow's view of its proof-materials address, on a workflow. */
  readonly materials?: ProofMaterialsAccess;
}): Promise<FaultProofTurn<MinFeeStep02Build>> => {
  if (fieldItemCbors.length !== FIELD_COUNT) {
    throw minFeeSubmitError("step-02 requires exactly nine field preimages.");
  }
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    family: MIN_FEE_CATEGORY_LABEL,
    lucid,
    contracts,
    categoryId,
    stepIndex: 1,
    threadOutRef,
  });
  const state = requireLinearFaultStepState({
    family: MIN_FEE_CATEGORY_LABEL,
    threadUtxo,
    signer,
    schema: MinFeeStep02Datum,
    stepIndex: 1,
  });
  const plans = planFields({
    state,
    nativeTxCompactCbor,
    witnessSet,
    fieldItemCbors,
    signer,
    publishCarriages,
  });
  const source = {
    compactCbor: Buffer.from(nativeTxCompactCbor, "hex"),
    witnessSetCompactCbor: encodeMidgardNativeTxWitnessSetCompact(
      witnessSetCore(witnessSet),
    ),
    fieldPreimageLengthsCbor: encodeMidgardNativeTxProofFieldLengths(
      plans.map((plan) => plan.preimage.length),
    ),
  };
  const boundary = minimumFeeFromProofSource({
    sourceKind: state.subject.source_kind === 1n ? "forced" : "normal",
    source,
    minFeeA: state.min_fee_a,
    minFeeB: state.min_fee_b,
  });
  const violation = hasMinFeeViolation({
    fee: state.bad_tx.body.fee,
    minFeeA: state.min_fee_a,
    minFeeB: state.min_fee_b,
    canonicalTxSize: boundary.canonicalTxSize,
  });
  if (
    !minFeeTerminalContradiction(state.subject, violation) &&
    !unsafeSkipLocalViolationCheckForTest
  ) {
    throw minFeeSubmitError(
      `fee ${state.bad_tx.body.fee.toString()} and exact minimum ${boundary.minimumFee.toString()} do not contradict the authenticated verdict.`,
    );
  }

  const published: UTxO[] = [...existingPublicationUtxos];
  if (publishMissingCarriages) {
    // Direct callers publish missing carriage as prerequisite turns. The
    // production workflow disables it so every publication is a distinct,
    // durable, authenticated action before this proof step is built.
    for (const [fieldIndex, planned] of plans.entries()) {
      // Tier-3 certified fields read only the minted §8.6 certificate in O(1);
      // chunks are never referenced by `min_fee/step_02`.
      if (planned.plan.tier !== "RawUtxo") continue;
      const carriage = await publishFaultProofFieldCarriage({
        materials,
        lucid,
        signer,
        planned,
        publisherAddress: signer.proofMaterialsAddress,
        label: `${STEP_LABEL} field ${fieldIndex.toString()}`,
      });
      if (isPrerequisiteTurn(carriage)) return carriage;
      published.push(...carriage);
    }
  }
  const stepReference = requireLinearFaultReferenceScript({
    family: MIN_FEE_CATEGORY_LABEL,
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[1].spendingScriptHash,
    stepIndex: 1,
  });
  const computationThreadMintCarriage = witnessMintingPolicyCarriage({
    script: contracts.computationThread.mintingScript,
    referenceUtxo: witnessReferenceScripts?.computationThreadMint,
    label: `${STEP_LABEL} computation-thread mint`,
  });
  const fraudProofMintCarriage = witnessMintingPolicyCarriage({
    script: contracts.fraudProof.mintingScript,
    referenceUtxo: witnessReferenceScripts?.fraudProofMint,
    label: `${STEP_LABEL} fraud-proof mint`,
  });
  // Every reference input the transaction reads; the field carriages index the
  // built set inside the redeemer. Tier-3 certified fields read only their
  // §8.6 certificate UTxOs, omitting chunk publications completely.
  const rawPublications = filterMinFeeRawPublicationUtxos(plans, published);
  const referenceInputs = uniqueUtxos([
    ...rawPublications,
    ...certificateUtxos,
    stepReference,
    ...computationThreadMintCarriage.referenceInputs,
    ...fraudProofMintCarriage.referenceInputs,
  ]);

  const funding = await fundStep(lucid, {
    signer,
    excluding: referenceInputs,
  });
  const fraudProofUnit = toUnit(
    contracts.fraudProof.policyId,
    threadToken.assetName,
  );
  const fraudProofDatum = Data.to(
    { fraud_prover: signer.paymentKeyHash },
    FraudProofTokenDatum,
  );
  const outputMatches = outputWithDatumAndUnitPredicate({
    address: contracts.fraudProof.spendingScriptAddress,
    datum: fraudProofDatum,
    unit: fraudProofUnit,
  });
  let spendLayout:
    | {
        readonly inputIndex: bigint;
        readonly outputIndex: bigint;
        readonly fraudProofMintRedeemerIndex: bigint;
      }
    | undefined;
  let computationThreadMintRedeemerIndex: bigint | undefined;
  const spendRedeemer = ((ctx) => {
    const fieldCarriages = plans.map(
      (planned, fieldIndex): FieldCarriage =>
        minFeeFieldCarriage({
          planned,
          referenceInputs: ctx.referenceInputs,
          certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
          label: `${STEP_LABEL} field ${fieldIndex.toString()}`,
        }),
    ) as unknown as MinFeeStep02Args["field_carriages"];
    requireOwnSpendPurpose(ctx, threadUtxo, STEP_LABEL);
    const layout = {
      inputIndex: requireInputIndex(ctx, threadUtxo, STEP_LABEL),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        outputMatches,
        `${STEP_LABEL} proof output`,
      ),
      fraudProofMintRedeemerIndex: requireMintRedeemerIndex(
        ctx,
        contracts.fraudProof.policyId,
        `${STEP_LABEL} proof mint`,
      ),
    };
    spendLayout = layout;
    return Data.to(
      {
        Continue: [
          {
            input_index: layout.inputIndex,
            output_index: layout.outputIndex,
            fraud_proof_mint_redeemer_index: layout.fraudProofMintRedeemerIndex,
            native_tx_compact_cbor: nativeTxCompactCbor,
            witness_set: witnessSet,
            field_carriages: fieldCarriages,
          },
        ],
      },
      MinFeeStep02SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const threadBurnRedeemer = ((ctx) => {
    requireOwnMintPurpose(
      ctx,
      contracts.computationThread.policyId,
      `${STEP_LABEL} thread burn`,
    );
    return Data.to(
      { Success: { burning_token_asset_name: threadToken.assetName } },
      FraudProofComputationThreadRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const proofMintRedeemer = ((ctx) => {
    requireOwnMintPurpose(
      ctx,
      contracts.fraudProof.policyId,
      `${STEP_LABEL} proof mint`,
    );
    const threadRedeemerIndex = requireMintRedeemerIndex(
      ctx,
      contracts.computationThread.policyId,
      `${STEP_LABEL} thread burn`,
    );
    computationThreadMintRedeemerIndex = threadRedeemerIndex;
    return Data.to(
      {
        computation_thread_token_asset_name: threadToken.assetName,
        computation_thread_mint_redeemer_index: threadRedeemerIndex,
      },
      FraudProofTokenMintRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const base = funding.tx
    .collectFrom([threadUtxo], spendRedeemer)
    .readFrom([...referenceInputs])
    .mintAssets({ [threadToken.unit]: -1n }, threadBurnRedeemer)
    .mintAssets({ [fraudProofUnit]: 1n }, proofMintRedeemer)
    .pay.ToContract(
      contracts.fraudProof.spendingScriptAddress,
      { kind: "inline", value: fraudProofDatum },
      {
        lovelace: threadUtxo.assets.lovelace ?? 0n,
        [fraudProofUnit]: 1n,
      },
    );
  const tx = fraudProofMintCarriage.attach(
    computationThreadMintCarriage.attach(base),
  );
  const signed = await completeStep(tx, funding);
  if (
    spendLayout === undefined ||
    computationThreadMintRedeemerIndex === undefined
  ) {
    throw minFeeSubmitError("step-02 layout was not resolved.");
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof min-fee step-02",
        utxo: referenceScriptUtxo,
        expectedScript: contracts.steps[1].spendingScript,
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
  return {
    transaction,
    fraudProofOutRef: `${transaction.txHash}#${spendLayout.outputIndex.toString()}`,
    fraudProofUnit,
    computationThreadUnit: threadToken.unit,
    fraudulentHeaderHash: threadToken.fraudulentHeaderHash,
    canonicalTxSize: boundary.canonicalTxSize,
    minimumFee: boundary.minimumFee,
    fee: state.bad_tx.body.fee,
    fieldPreimageLengths: plans.map((plan) => plan.preimage.length),
    fieldCarriageTiers: plans.map((plan) => plan.plan.tier),
    inputIndex: Number(spendLayout.inputIndex),
    outputIndex: Number(spendLayout.outputIndex),
  };
};
