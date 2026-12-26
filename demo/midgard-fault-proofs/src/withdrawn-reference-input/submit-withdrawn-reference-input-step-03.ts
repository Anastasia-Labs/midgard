/**
 * `withdrawn-reference-input` step-03 submitter: the
 * proven verdict finalizes — the computation-thread NFT burns and the
 * permanent fraud-proof token mints to the fraud-proof address under the
 * generic finalization validations.
 *
 * The withdrawal's validity, exact out-ref, counted-root binding and MPF proof
 * are checked locally before the same facts are enforced by the validator.
 */
import {
  commitCountedRootProgram,
  requireInputIndex,
  requireMintRedeemerIndex,
  requireOwnMintPurpose,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
  ROOT_DOMAINS,
  type WithdrawalSourceMembershipProof,
} from "@al-ft/midgard-sdk/core";
import {
  FraudProofComputationThreadRedeemer,
  FraudProofTokenDatum,
  FraudProofTokenMintRedeemer,
  WithdrawnReferenceInputStep03CarriedSpendRedeemer,
  WithdrawnReferenceInputStep03Datum,
  WithdrawnReferenceInputStep03SpendRedeemer,
  type WithdrawnReferenceInputStep03State,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  requireLinearFaultReferenceScript,
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { type ResolvedProverSigner } from "../runtime.js";
import { completeStep, fundStep } from "../step-completion.js";
import { finishStep } from "../step-completion.js";
import { outputWithDatumAndUnitPredicate, uniqueUtxos } from "../tx-layout.js";
import {
  type FaultProofWitnessReferenceScripts,
  witnessMintingPolicyCarriage,
} from "../witness-reference-scripts.js";
import { type LocallyEvaluatedTransaction } from "../workflow/transaction-boundary.js";
import {
  WITHDRAWN_REFERENCE_INPUT_CATEGORY_LABEL,
  type WithdrawnReferenceInputContracts,
} from "./contracts.js";
import { verifyWithdrawnReferenceInputMembership } from "./prepare-withdrawn-reference-input.js";
import {
  buildWithdrawnReferenceInputStructuredEvidenceTree,
  resolveWithdrawnReferenceInputStructuredEvidence,
  type WithdrawnReferenceInputMembershipCarriageMode,
  withdrawnReferenceInputStepLabel,
  withdrawnReferenceInputSubmitError,
} from "./submit-common.js";

const STEP_LABEL = withdrawnReferenceInputStepLabel(2);

export type WithdrawnReferenceInputStep03Build = {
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
  readonly state: WithdrawnReferenceInputStep03State;
  readonly withdrawalMembership: WithdrawalSourceMembershipProof;
  readonly inputIndex: number;
  readonly outputIndex: number;
  readonly computationThreadMintRedeemerIndex: number;
  readonly fraudProofMintRedeemerIndex: number;
  readonly referenceScriptOutRef: string;
};

type Step03SpendLayout = {
  readonly inputIndex: bigint;
  readonly outputIndex: bigint;
  readonly fraudProofMintRedeemerIndex: bigint;
};

export const buildWithdrawnReferenceInputStep03 = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  withdrawalMembership,
  evidenceReferences,
  membershipCarriageMode,
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: WithdrawnReferenceInputContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly withdrawalMembership: WithdrawalSourceMembershipProof;
  /** Published `StructuredDataCarriage` inline-datum UTxOs; when present, step-03 sends `StructuredEvidence`. */
  readonly evidenceReferences?: readonly UTxO[];
  /** Optional inline envelope selector when `evidenceReferences` is omitted (`"bare"` by default). */
  readonly membershipCarriageMode?: WithdrawnReferenceInputMembershipCarriageMode;
  readonly referenceScriptUtxo: UTxO;
  readonly witnessReferenceScripts: FaultProofWitnessReferenceScripts;
}): Promise<WithdrawnReferenceInputStep03Build> => {
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    family: WITHDRAWN_REFERENCE_INPUT_CATEGORY_LABEL,
    lucid,
    contracts,
    categoryId,
    stepIndex: 2,
    threadOutRef,
  });
  const state: WithdrawnReferenceInputStep03State = requireLinearFaultStepState(
    {
      family: WITHDRAWN_REFERENCE_INPUT_CATEGORY_LABEL,
      threadUtxo,
      signer,
      schema: WithdrawnReferenceInputStep03Datum,
      stepIndex: 2,
    },
  );
  if (withdrawalMembership.domain !== ROOT_DOMAINS.withdrawals) {
    throw withdrawnReferenceInputSubmitError(
      `withdrawal membership domain is ${withdrawalMembership.domain}, not ${ROOT_DOMAINS.withdrawals}.`,
    );
  }
  if (
    withdrawalMembership.root !== state.blocks_withdrawals_root ||
    withdrawalMembership.count !== state.blocks_withdrawal_count
  ) {
    throw withdrawnReferenceInputSubmitError(
      "withdrawal membership root/count do not match the committed block state.",
    );
  }
  if (withdrawalMembership.value.validity !== "WithdrawalIsValid") {
    throw withdrawnReferenceInputSubmitError("withdrawal-not-valid");
  }
  const withdrawn = withdrawalMembership.value.body.l2_outref;
  if (
    withdrawn.transactionId !== state.missing_reference_input.tx_id ||
    withdrawn.outputIndex !== state.missing_reference_input.output_index
  ) {
    throw withdrawnReferenceInputSubmitError(
      "withdrawal l2_outref does not equal the challenged reference input.",
    );
  }
  const countedRoot = await Effect.runPromise(
    commitCountedRootProgram({
      domain: ROOT_DOMAINS.withdrawals,
      phasRoot: withdrawalMembership.phas_root,
      count: withdrawalMembership.count,
    }),
  );
  if (countedRoot !== withdrawalMembership.root) {
    throw withdrawnReferenceInputSubmitError(
      "withdrawal membership phas_root/count do not derive the committed counted root.",
    );
  }
  verifyWithdrawnReferenceInputMembership(withdrawalMembership);
  const structuredPlan = resolveWithdrawnReferenceInputStructuredEvidence({
    membership: withdrawalMembership,
    evidenceReferences,
    membershipCarriageMode,
  });

  const computationThreadCarriage = witnessMintingPolicyCarriage({
    script: contracts.computationThread.mintingScript,
    referenceUtxo: witnessReferenceScripts?.computationThreadMint,
    label: `${STEP_LABEL} computation-thread mint`,
  });
  const fraudProofCarriage = witnessMintingPolicyCarriage({
    script: contracts.fraudProof.mintingScript,
    referenceUtxo: witnessReferenceScripts?.fraudProofMint,
    label: `${STEP_LABEL} fraud-proof mint`,
  });

  const funding = await fundStep(lucid, {
    signer,
    ...(evidenceReferences === undefined
      ? {}
      : { excluding: evidenceReferences }),
  });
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
  let spendLayout: Step03SpendLayout | undefined;
  let computationThreadMintRedeemerIndex: bigint | undefined;

  const spendRedeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, STEP_LABEL);
    const layout: Step03SpendLayout = {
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
    if (structuredPlan !== undefined && evidenceReferences !== undefined) {
      return Data.to(
        {
          Continue: [
            {
              input_index: layout.inputIndex,
              output_index: layout.outputIndex,
              fraud_proof_mint_redeemer_index:
                layout.fraudProofMintRedeemerIndex,
              withdrawal_membership: {
                StructuredEvidence: {
                  tree: buildWithdrawnReferenceInputStructuredEvidenceTree({
                    planned: structuredPlan,
                    evidenceReferences,
                    ctx,
                  }),
                },
              },
            },
          ],
        },
        WithdrawnReferenceInputStep03CarriedSpendRedeemer,
      );
    }
    if (membershipCarriageMode === "inline") {
      return Data.to(
        {
          Continue: [
            {
              input_index: layout.inputIndex,
              output_index: layout.outputIndex,
              fraud_proof_mint_redeemer_index:
                layout.fraudProofMintRedeemerIndex,
              withdrawal_membership: {
                InlineEvidence: { value: withdrawalMembership },
              },
            },
          ],
        },
        WithdrawnReferenceInputStep03CarriedSpendRedeemer,
      );
    }
    return Data.to(
      {
        Continue: [
          {
            input_index: layout.inputIndex,
            output_index: layout.outputIndex,
            fraud_proof_mint_redeemer_index: layout.fraudProofMintRedeemerIndex,
            withdrawal_membership: withdrawalMembership,
          },
        ],
      },
      WithdrawnReferenceInputStep03SpendRedeemer,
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
    );
  const stepReference = requireLinearFaultReferenceScript({
    family: WITHDRAWN_REFERENCE_INPUT_CATEGORY_LABEL,
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[2].spendingScriptHash,
    stepIndex: 2,
  });
  const withReferences = base.readFrom([
    ...uniqueUtxos([
      ...(evidenceReferences ?? []),
      stepReference,
      ...computationThreadCarriage.referenceInputs,
      ...fraudProofCarriage.referenceInputs,
    ]),
  ]);
  const tx = fraudProofCarriage.attach(
    computationThreadCarriage.attach(withReferences),
  );

  const signed = await completeStep(tx, funding);
  if (
    spendLayout === undefined ||
    computationThreadMintRedeemerIndex === undefined
  ) {
    throw withdrawnReferenceInputSubmitError(
      "BuildTxWithRedeemer did not resolve the step-03 layout.",
    );
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof withdrawn-reference-input step-03",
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
    state,
    withdrawalMembership,
    inputIndex: Number(spendLayout.inputIndex),
    outputIndex: Number(spendLayout.outputIndex),
    computationThreadMintRedeemerIndex: Number(
      computationThreadMintRedeemerIndex,
    ),
    fraudProofMintRedeemerIndex: Number(
      spendLayout.fraudProofMintRedeemerIndex,
    ),
    referenceScriptOutRef: `${stepReference.txHash}#${stepReference.outputIndex.toString()}`,
  };
};
