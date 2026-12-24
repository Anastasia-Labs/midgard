import {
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
  WithdrawnInputStep03CarriedSpendRedeemer,
  WithdrawnInputStep03Datum,
  WithdrawnInputStep03SpendRedeemer,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  toUnit,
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
import { outputWithDatumAndUnitPredicate, uniqueUtxos } from "../tx-layout.js";
import {
  type FaultProofWitnessReferenceScripts,
  witnessMintingPolicyCarriage,
} from "../witness-reference-scripts.js";
import { type LocallyEvaluatedTransaction } from "../workflow/transaction-boundary.js";
import {
  WITHDRAWN_INPUT_CATEGORY_LABEL,
  type WithdrawnInputContracts,
} from "./contracts.js";
import {
  buildWithdrawnInputStructuredEvidenceTree,
  resolveWithdrawnInputStructuredEvidence,
  type WithdrawnInputMembershipCarriageMode,
  withdrawnInputSubmitError,
} from "./submit-common.js";

export type WithdrawnInputStep03Build = {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly fraudProofOutRef: string;
  readonly fraudProofUnit: string;
  readonly fraudProofAddress: string;
  readonly fraudulentHeaderHash: string;
};

export const buildWithdrawnInputStep03 = async ({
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
  readonly contracts: WithdrawnInputContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly withdrawalMembership: WithdrawalSourceMembershipProof;
  /** Published `StructuredDataCarriage` inline-datum UTxOs; when present, step-03 sends `StructuredEvidence`. */
  readonly evidenceReferences?: readonly UTxO[];
  /** Optional inline envelope selector when `evidenceReferences` is omitted (`"bare"` by default). */
  readonly membershipCarriageMode?: WithdrawnInputMembershipCarriageMode;
  readonly referenceScriptUtxo: UTxO;
  readonly witnessReferenceScripts: FaultProofWitnessReferenceScripts;
}): Promise<WithdrawnInputStep03Build> => {
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    family: WITHDRAWN_INPUT_CATEGORY_LABEL,
    lucid,
    contracts,
    categoryId,
    stepIndex: 2,
    threadOutRef,
  });
  const state = requireLinearFaultStepState({
    family: WITHDRAWN_INPUT_CATEGORY_LABEL,
    threadUtxo,
    signer,
    schema: WithdrawnInputStep03Datum,
    stepIndex: 2,
  });
  const stepReference = requireLinearFaultReferenceScript({
    family: WITHDRAWN_INPUT_CATEGORY_LABEL,
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[2].spendingScriptHash,
    stepIndex: 2,
  });
  if (
    withdrawalMembership.domain !== ROOT_DOMAINS.withdrawals ||
    withdrawalMembership.root !== state.blocks_withdrawals_root ||
    withdrawalMembership.count !== state.blocks_withdrawal_count
  ) {
    throw withdrawnInputSubmitError(
      "withdrawal membership does not name the counted withdrawals commitment carried by the thread.",
    );
  }

  const structuredPlan = resolveWithdrawnInputStructuredEvidence({
    membership: withdrawalMembership,
    evidenceReferences,
    membershipCarriageMode,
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
  const outputMatches = outputWithDatumAndUnitPredicate({
    address: contracts.fraudProof.spendingScriptAddress,
    datum: fraudProofDatum,
    unit: fraudProofUnit,
  });
  let layout:
    | {
        readonly inputIndex: bigint;
        readonly outputIndex: bigint;
        readonly fraudProofMintRedeemerIndex: bigint;
      }
    | undefined;
  let computationThreadMintRedeemerIndex: bigint | undefined;
  const spendRedeemer = ((ctx) => {
    requireOwnSpendPurpose(
      ctx,
      threadUtxo,
      `${WITHDRAWN_INPUT_CATEGORY_LABEL} step 03`,
    );
    layout = {
      inputIndex: requireInputIndex(
        ctx,
        threadUtxo,
        `${WITHDRAWN_INPUT_CATEGORY_LABEL} step 03`,
      ),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        outputMatches,
        `${WITHDRAWN_INPUT_CATEGORY_LABEL} fraud proof`,
      ),
      fraudProofMintRedeemerIndex: requireMintRedeemerIndex(
        ctx,
        contracts.fraudProof.policyId,
        `${WITHDRAWN_INPUT_CATEGORY_LABEL} fraud-proof mint`,
      ),
    };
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
                  tree: buildWithdrawnInputStructuredEvidenceTree({
                    planned: structuredPlan,
                    evidenceReferences,
                    ctx,
                  }),
                },
              },
            },
          ],
        },
        WithdrawnInputStep03CarriedSpendRedeemer,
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
        WithdrawnInputStep03CarriedSpendRedeemer,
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
      WithdrawnInputStep03SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const threadBurnRedeemer = ((ctx) => {
    requireOwnMintPurpose(
      ctx,
      contracts.computationThread.policyId,
      `${WITHDRAWN_INPUT_CATEGORY_LABEL} thread burn`,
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
      `${WITHDRAWN_INPUT_CATEGORY_LABEL} fraud-proof mint`,
    );
    computationThreadMintRedeemerIndex = requireMintRedeemerIndex(
      ctx,
      contracts.computationThread.policyId,
      `${WITHDRAWN_INPUT_CATEGORY_LABEL} thread burn`,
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

  const computationThreadMintCarriage = witnessMintingPolicyCarriage({
    script: contracts.computationThread.mintingScript,
    referenceUtxo: witnessReferenceScripts?.computationThreadMint,
    label: "withdrawn-input step-03 computation-thread mint",
  });
  const fraudProofMintCarriage = witnessMintingPolicyCarriage({
    script: contracts.fraudProof.mintingScript,
    referenceUtxo: witnessReferenceScripts?.fraudProofMint,
    label: "withdrawn-input step-03 fraud-proof mint",
  });
  const referenceInputs = uniqueUtxos([
    ...(evidenceReferences ?? []),
    stepReference,
    ...computationThreadMintCarriage.referenceInputs,
    ...fraudProofMintCarriage.referenceInputs,
  ]);
  const base = funding.tx
    .collectFrom([threadUtxo], spendRedeemer)
    .readFrom([...referenceInputs])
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
  const tx = fraudProofMintCarriage.attach(
    computationThreadMintCarriage.attach(base),
  );
  const signed = await completeStep(tx, funding);
  if (
    layout === undefined ||
    computationThreadMintRedeemerIndex === undefined
  ) {
    throw withdrawnInputSubmitError("step-03 layout was not resolved.");
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof withdrawn-input step-03",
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
    fraudProofOutRef: `${transaction.txHash}#${layout.outputIndex.toString()}`,
    fraudProofUnit,
    fraudProofAddress: contracts.fraudProof.spendingScriptAddress,
    fraudulentHeaderHash: threadToken.fraudulentHeaderHash,
  };
};
