/**
 * `native-script-decoding` step-04 submitter: the
 * proven verdict finalizes — the computation-thread NFT burns and the
 * permanent fraud-proof token mints to the fraud-proof address under the
 * generic finalization validations.
 *
 * The validator's per-direction shape gates are re-checked locally first:
 * direction A needs a refusal class in {0, 1, 2}; direction B needs a
 * forced source, the class-0 contradiction marker, and an accused class in
 * the family's domain.
 */
import {
  requireInputIndex,
  requireMintRedeemerIndex,
  requireOwnMintPurpose,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import type { NativeScriptDecodingAnyScanThreadState } from "@al-ft/midgard-sdk/fraud-proof";
import {
  decodeNativeScriptDecodingScanStepDatum,
  FraudProofComputationThreadRedeemer,
  FraudProofTokenDatum,
  FraudProofTokenMintRedeemer,
  isNativeScriptDecodingCompoundScanState,
  NATIVE_SCRIPT_DECODING_CLASS_PENDING,
  NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_ACCEPTANCE,
  NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_REJECTION,
  NATIVE_SCRIPT_DECODING_REFUSAL_CLASS_DEPTH_LIMIT,
  NATIVE_SCRIPT_DECODING_REFUSAL_CLASS_MALFORMED,
  NATIVE_SCRIPT_DECODING_REFUSAL_CLASS_NODE_LIMIT,
  NATIVE_SCRIPT_DECODING_SOURCE_KIND_FORCED,
  NativeScriptDecodingStep04SpendRedeemer,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";

import { outRefLabel, type ResolvedProverSigner } from "../runtime.js";
import { completeStep, fundStep } from "../step-completion.js";
import { finishStep } from "../step-completion.js";
import { outputWithDatumAndUnitPredicate } from "../tx-layout.js";
import {
  type FaultProofWitnessReferenceScripts,
  witnessMintingPolicyCarriage,
} from "../witness-reference-scripts.js";
import { type LocallyEvaluatedTransaction } from "../workflow/transaction-boundary.js";
import type { NativeScriptDecodingContracts } from "./contracts.js";
import { nativeScriptDecodingCompoundFaultAdmitted } from "./evidence.js";
import {
  nativeScriptDecodingStepLabel,
  nativeScriptDecodingSubmitError,
  requireNativeScriptDecodingReferenceScript,
  requireNativeScriptDecodingThreadUtxo,
} from "./submit-common.js";

const STEP_LABEL = nativeScriptDecodingStepLabel(5);

const IN_DOMAIN_CLASSES: readonly bigint[] = [
  NATIVE_SCRIPT_DECODING_REFUSAL_CLASS_MALFORMED,
  NATIVE_SCRIPT_DECODING_REFUSAL_CLASS_NODE_LIMIT,
  NATIVE_SCRIPT_DECODING_REFUSAL_CLASS_DEPTH_LIMIT,
];

/** Twin of the validator's per-direction closed-verdict shape gate. */
export const assertNativeScriptDecodingStep04Finalizable = (
  state: NativeScriptDecodingAnyScanThreadState,
): void => {
  if (!IN_DOMAIN_CLASSES.includes(state.refusal_class)) {
    throw nativeScriptDecodingSubmitError(
      `step-04 finalizes a refusal class in {0, 1, 2}; the thread carries ${state.refusal_class.toString()}.`,
    );
  }
  if (state.direction === NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_REJECTION) {
    if (state.source_kind !== NATIVE_SCRIPT_DECODING_SOURCE_KIND_FORCED) {
      throw nativeScriptDecodingSubmitError(
        "direction B finalizes forced threads only: nothing but a forced leaf carries an explicit rejection to dispute.",
      );
    }
    if (state.scan_reason_class === NATIVE_SCRIPT_DECODING_CLASS_PENDING) {
      if (!isNativeScriptDecodingCompoundScanState(state)) {
        throw nativeScriptDecodingSubmitError(
          "a Phase-7 compound direction-B thread must carry the 17-field [subject, body_network_mismatch] suffix.",
        );
      }
      if (
        state.subject.direction !==
          NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_REJECTION ||
        state.subject.rejection_reason === null ||
        !nativeScriptDecodingCompoundFaultAdmitted(
          state.subject.rejection_reason,
          state.body_network_mismatch,
        )
      ) {
        throw nativeScriptDecodingSubmitError(
          "the Phase-7 compound direction-B subject does not name a Phase 8..12 forced rejection.",
        );
      }
      return;
    }
    if (isNativeScriptDecodingCompoundScanState(state)) {
      throw nativeScriptDecodingSubmitError(
        "a direct direction-B thread must carry the 15-field state without trailing compound fields.",
      );
    }
    if (!IN_DOMAIN_CLASSES.includes(state.scan_reason_class)) {
      throw nativeScriptDecodingSubmitError(
        `the accused class ${state.scan_reason_class.toString()} is outside the family's {0, 1, 2} domain.`,
      );
    }
    if (
      state.refusal_class !== NATIVE_SCRIPT_DECODING_REFUSAL_CLASS_MALFORMED &&
      state.refusal_class === state.scan_reason_class
    ) {
      throw nativeScriptDecodingSubmitError(
        `direction B cannot finalize refusal class ${state.refusal_class.toString()} matching accused class ${state.scan_reason_class.toString()}.`,
      );
    }
    return;
  }
  if (
    state.direction !== NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_ACCEPTANCE
  ) {
    throw nativeScriptDecodingSubmitError(
      `thread state carries direction ${state.direction.toString()}, outside {0, 1}.`,
    );
  }
  if (isNativeScriptDecodingCompoundScanState(state)) {
    throw nativeScriptDecodingSubmitError(
      "direction A must carry the 15-field state without trailing compound fields.",
    );
  }
};

export type NativeScriptDecodingStep04Build = {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly walletSource: string;
  readonly proverAddress: string;
  readonly fraudProver: string;
  readonly threadOutRef: string;
  readonly fraudProofOutRef: string;
  readonly fraudulentHeaderHash: string;
  readonly computationThreadUnit: string;
  readonly fraudProofPolicyId: string;
  readonly fraudProofAssetName: string;
  readonly fraudProofUnit: string;
  readonly fraudProofAddress: string;
  /** The closed verdict the token finalized. */
  readonly scanState: NativeScriptDecodingAnyScanThreadState;
  readonly inputIndex: number;
  readonly outputIndex: number;
  readonly computationThreadMintRedeemerIndex: number;
  readonly fraudProofMintRedeemerIndex: number;
};

type Step04SpendLayout = {
  readonly inputIndex: bigint;
  readonly outputIndex: bigint;
  readonly fraudProofMintRedeemerIndex: bigint;
};

export const buildNativeScriptDecodingStep04 = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: NativeScriptDecodingContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  /** The mandatory published step-04 reference script. */
  readonly referenceScriptUtxo: UTxO;
  /** Required published witness reference scripts for this transaction. */
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}): Promise<NativeScriptDecodingStep04Build> => {
  const { threadUtxo, threadToken } =
    await requireNativeScriptDecodingThreadUtxo({
      lucid,
      contracts,
      categoryId,
      stepIndex: 5,
      threadOutRef,
    });
  if (threadUtxo.datum == null) {
    throw nativeScriptDecodingSubmitError(
      `thread UTxO ${outRefLabel(threadUtxo)} at ${STEP_LABEL} has no inline datum.`,
    );
  }
  const decodedDatum = decodeNativeScriptDecodingScanStepDatum(
    threadUtxo.datum,
  );
  if (decodedDatum.fraud_prover !== signer.paymentKeyHash) {
    throw nativeScriptDecodingSubmitError(
      `${STEP_LABEL} thread names fraud prover ${decodedDatum.fraud_prover}, not the signing wallet ${signer.paymentKeyHash}.`,
    );
  }
  if (decodedDatum.data === null) {
    throw nativeScriptDecodingSubmitError(
      `${STEP_LABEL} thread datum carries no step state.`,
    );
  }
  const state: NativeScriptDecodingAnyScanThreadState = decodedDatum.data;
  assertNativeScriptDecodingStep04Finalizable(state);

  const funding = await fundStep(lucid, { signer });
  const fraudProofUnit = toUnit(
    contracts.fraudProof.policyId,
    threadToken.assetName,
  );
  const fraudProofDatum = Data.to(
    { fraud_prover: signer.paymentKeyHash },
    FraudProofTokenDatum,
  );
  const fraudProofOutputMatches = outputWithDatumAndUnitPredicate({
    address: contracts.fraudProof.spendingScriptAddress,
    datum: fraudProofDatum,
    unit: fraudProofUnit,
  });
  let spendLayout: Step04SpendLayout | undefined;
  let computationThreadMintRedeemerIndex: bigint | undefined;

  const spendRedeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, STEP_LABEL);
    const layout: Step04SpendLayout = {
      inputIndex: requireInputIndex(ctx, threadUtxo, STEP_LABEL),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        fraudProofOutputMatches,
        `${STEP_LABEL} fraud-proof`,
      ),
      fraudProofMintRedeemerIndex: requireMintRedeemerIndex(
        ctx,
        contracts.fraudProof.policyId,
        `${STEP_LABEL} fraud-proof`,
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
          },
        ],
      },
      NativeScriptDecodingStep04SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;

  const threadBurnRedeemer = ((ctx) => {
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
    computationThreadMintRedeemerIndex = requireMintRedeemerIndex(
      ctx,
      contracts.computationThread.policyId,
      `${STEP_LABEL} computation-thread burn`,
    );
    return Data.to(
      {
        computation_thread_token_asset_name: threadToken.assetName,
        computation_thread_mint_redeemer_index:
          computationThreadMintRedeemerIndex,
      },
      FraudProofTokenMintRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;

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
    requireNativeScriptDecodingReferenceScript({
      utxo: referenceScriptUtxo,
      expectedScriptHash: contracts.steps[5].spendingScriptHash,
      stepIndex: 5,
    }),
    ...computationThreadBurnCarriage.referenceInputs,
    ...fraudProofMintCarriage.referenceInputs,
  ];
  const base = funding.tx
    .collectFrom([threadUtxo], spendRedeemer)
    .mintAssets({ [threadToken.unit]: -1n }, threadBurnRedeemer)
    .mintAssets({ [fraudProofUnit]: 1n }, fraudProofMintRedeemer)
    .pay.ToContract(
      contracts.fraudProof.spendingScriptAddress,
      { kind: "inline", value: fraudProofDatum },
      {
        lovelace: threadUtxo.assets.lovelace ?? 0n,
        [fraudProofUnit]: 1n,
      },
    )
    .readFrom(referenceInputs);
  const tx = fraudProofMintCarriage.attach(
    computationThreadBurnCarriage.attach(base),
  );

  const signed = await completeStep(tx, funding);
  if (
    spendLayout === undefined ||
    computationThreadMintRedeemerIndex === undefined
  ) {
    throw nativeScriptDecodingSubmitError(
      "BuildTxWithRedeemer did not resolve the step-04 layout.",
    );
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof native-script-decoding step-04",
        utxo: referenceScriptUtxo,
        expectedScript: contracts.steps[5].spendingScript,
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
    walletSource: signer.source,
    proverAddress: signer.address,
    fraudProver: signer.paymentKeyHash,
    threadOutRef,
    fraudProofOutRef: `${transaction.txHash}#${spendLayout.outputIndex.toString()}`,
    fraudulentHeaderHash: threadToken.fraudulentHeaderHash,
    computationThreadUnit: threadToken.unit,
    fraudProofPolicyId: contracts.fraudProof.policyId,
    fraudProofAssetName: threadToken.assetName,
    fraudProofUnit,
    fraudProofAddress: contracts.fraudProof.spendingScriptAddress,
    scanState: state,
    inputIndex: Number(spendLayout.inputIndex),
    outputIndex: Number(spendLayout.outputIndex),
    computationThreadMintRedeemerIndex: Number(
      computationThreadMintRedeemerIndex,
    ),
    fraudProofMintRedeemerIndex: Number(
      spendLayout.fraudProofMintRedeemerIndex,
    ),
  };
};
