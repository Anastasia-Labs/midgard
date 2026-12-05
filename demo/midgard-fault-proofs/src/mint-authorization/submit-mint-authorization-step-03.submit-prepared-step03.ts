import {
  type NativeTxWitnessSetCompact,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  type MintAuthorizationStep03Args,
  MintAuthorizationStep03Datum,
  MintAuthorizationStep03SpendRedeemer,
  type MintAuthorizationStep03State,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  faultProofFieldOpening,
  planFaultProofFieldOpening,
} from "../field-opening.js";
import {
  requireLinearFaultReferenceScript,
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { type ResolvedProverSigner } from "../runtime.js";
import { completeStep, finishStep, fundStep } from "../step-completion.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import { witnessSpendingValidatorCarriage } from "../witness-reference-scripts.js";
import type { ProofMaterialsAccess } from "../workflow/proof-materials-view.js";
import { type LocallyEvaluatedTransaction } from "../workflow/transaction-boundary.js";
import {
  MINT_AUTHORIZATION_CATEGORY_LABEL,
  type MintAuthorizationContracts,
} from "./contracts.js";
import {
  mintAuthorizationStepLabel,
  mintAuthorizationSubmitError,
} from "./submit-common.js";

export const STEP_LABEL = mintAuthorizationStepLabel(2);

export type MintAuthorizationStep03Build = {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly walletSource: string;
  readonly proverAddress: string;
  readonly fraudProver: string;
  readonly threadOutRef: string;
  readonly nextThreadOutRef: string;
  readonly fraudulentHeaderHash: string;
  readonly computationThreadUnit: string;
  readonly nextStepAddress: string;
  readonly inputIndex: number;
  readonly outputIndex: number;
};

export type Step03Shared = {
  readonly lucid: LucidEvolution;
  readonly contracts: MintAuthorizationContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  /** The bound transaction's compact CBOR, hex. */
  readonly nativeTxCompactCbor: string;
  /** The bound transaction's witness-set compact (three §5.1 hashes). */
  readonly witnessSet: NativeTxWitnessSetCompact;
  /** Pre-minted §8.6 certificate when the planner selects tier 3. */
  readonly certificateUtxo?: UTxO;
  /** Authenticated workflow publications; avoids publishing inside step capture. */
  readonly publishedCarriageUtxos?: readonly UTxO[];
  /** The mandatory published step-03 reference script. */
  readonly referenceScriptUtxo?: UTxO;
  /** The workflow's view of its proof-materials address, on a workflow. */
  readonly materials?: ProofMaterialsAccess;
};

export const prepareThread = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
}: Step03Shared) => {
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    family: MINT_AUTHORIZATION_CATEGORY_LABEL,
    lucid,
    contracts,
    categoryId,
    stepIndex: 2,
    threadOutRef,
  });
  const state: MintAuthorizationStep03State = requireLinearFaultStepState({
    family: MINT_AUTHORIZATION_CATEGORY_LABEL,
    threadUtxo,
    signer,
    schema: MintAuthorizationStep03Datum,
    stepIndex: 2,
  });
  return { threadUtxo, threadToken, state };
};

export const buildPreparedStep03 = async ({
  shared,
  threadUtxo,
  threadToken,
  planned,
  carriageUtxos,
  fieldReferenceInputs,
  fieldIndex,
  nextStepIndex,
  nextStepDatum,
  argsOf,
}: {
  readonly shared: Step03Shared;
  readonly threadUtxo: UTxO;
  readonly threadToken: {
    readonly unit: string;
    readonly fraudulentHeaderHash: string;
  };
  readonly planned: ReturnType<typeof planFaultProofFieldOpening>;
  readonly carriageUtxos: readonly UTxO[];
  readonly fieldReferenceInputs: readonly UTxO[];
  readonly fieldIndex: number;
  readonly nextStepIndex: 3 | 4 | 5 | 6;
  readonly nextStepDatum: string;
  readonly argsOf: (
    layout: {
      readonly inputIndex: bigint;
      readonly outputIndex: bigint;
    },
    fieldOpening: ReturnType<typeof faultProofFieldOpening>,
    ctx: Parameters<BuildTxWithRedeemer>[0],
  ) => MintAuthorizationStep03Args;
}): Promise<MintAuthorizationStep03Build> => {
  const { lucid, contracts, signer, referenceScriptUtxo } = shared;
  const stepReference =
    referenceScriptUtxo === undefined
      ? undefined
      : requireLinearFaultReferenceScript({
          family: MINT_AUTHORIZATION_CATEGORY_LABEL,
          utxo: referenceScriptUtxo,
          expectedScriptHash: contracts.steps[2].spendingScriptHash,
          stepIndex: 2,
        });
  const stepCarriage = witnessSpendingValidatorCarriage({
    script: contracts.steps[2].spendingScript,
    referenceUtxo: stepReference,
    label: `${STEP_LABEL} spending validator`,
  });
  // §8.7 indices count into the transaction's COMPLETE reference-input set:
  // the field carriage plus the step's own reference script.
  const referenceInputs = [
    ...fieldReferenceInputs,
    ...stepCarriage.referenceInputs,
  ];
  const funding = await fundStep(lucid, {
    signer,
    excluding: carriageUtxos,
  });
  const nextOutputMatches = computationThreadOutputPredicate({
    address: contracts.steps[nextStepIndex].spendingScriptAddress,
    datum: nextStepDatum,
    unit: threadToken.unit,
  });
  let resolvedLayout:
    | { readonly inputIndex: bigint; readonly outputIndex: bigint }
    | undefined;
  const redeemer = ((ctx) => {
    const fieldOpening = faultProofFieldOpening({
      planned,
      referenceInputs: ctx.referenceInputs,
      certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
      label: `${STEP_LABEL} field ${fieldIndex.toString()}`,
    });
    requireOwnSpendPurpose(ctx, threadUtxo, STEP_LABEL);
    const layout = {
      inputIndex: requireInputIndex(ctx, threadUtxo, STEP_LABEL),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        nextOutputMatches,
        `${STEP_LABEL} output`,
      ),
    };
    resolvedLayout = layout;
    return Data.to(
      { Continue: [argsOf(layout, fieldOpening, ctx)] },
      MintAuthorizationStep03SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const threadAssets = {
    lovelace: threadUtxo.assets.lovelace ?? 0n,
    [threadToken.unit]: 1n,
  };

  const withInputs = funding.tx.collectFrom([threadUtxo], redeemer);
  const withReferences =
    referenceInputs.length === 0
      ? withInputs
      : withInputs.readFrom(referenceInputs);
  const paid = withReferences.pay.ToContract(
    contracts.steps[nextStepIndex].spendingScriptAddress,
    { kind: "inline", value: nextStepDatum },
    threadAssets,
  );
  const tx = stepCarriage.attach(paid);

  const signed = await completeStep(tx, funding);
  if (resolvedLayout === undefined) {
    throw mintAuthorizationSubmitError(
      "BuildTxWithRedeemer did not resolve the step-03 layout.",
    );
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof mint-authorization step-03",
        utxo: referenceScriptUtxo,
        expectedScript: contracts.steps[2].spendingScript,
      },
    ],
  });

  return {
    transaction,
    walletSource: signer.source,
    proverAddress: signer.address,
    fraudProver: signer.paymentKeyHash,
    threadOutRef: shared.threadOutRef,
    nextThreadOutRef: `${transaction.txHash}#${resolvedLayout.outputIndex.toString()}`,
    fraudulentHeaderHash: threadToken.fraudulentHeaderHash,
    computationThreadUnit: threadToken.unit,
    nextStepAddress: contracts.steps[nextStepIndex].spendingScriptAddress,
    inputIndex: Number(resolvedLayout.inputIndex),
    outputIndex: Number(resolvedLayout.outputIndex),
  };
};
