/** Terminal handoff: burn the thread NFT and mint the permanent fraud token. */
import {
  FRAUD_PROOF_CATALOGUE_CATEGORY_IDS,
  requireInputIndex,
  requireMintRedeemerIndex,
  requireOwnMintPurpose,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
  type WithdrawalMistagPreparedEvidence,
  WithdrawalMistagStep05Datum,
  WithdrawalMistagStep05SpendRedeemer,
} from "@al-ft/midgard-sdk/core";
import {
  FraudProofComputationThreadRedeemer,
  FraudProofTokenDatum,
  FraudProofTokenMintRedeemer,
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
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { type ResolvedProverSigner } from "../runtime.js";
import { completeStep, finishStep, fundStep } from "../step-completion.js";
import { outputWithDatumAndUnitPredicate } from "../tx-layout.js";
import {
  type FaultProofWitnessReferenceScripts,
  witnessMintingPolicyCarriage,
} from "../witness-reference-scripts.js";
import {
  WITHDRAWAL_MISTAG_CATEGORY_LABEL,
  type WithdrawalMistagContracts,
} from "./contracts.js";
import {
  withdrawalMistagError,
  withdrawalMistagStepLabel,
} from "./submit-common.js";
import { withdrawalMistagStates } from "./submit-withdrawal-mistag-steps.step-args.js";

export const buildWithdrawalMistagStep05 = async ({
  lucid,
  contracts,
  signer,
  prepared,
  threadOutRef,
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: WithdrawalMistagContracts;
  readonly signer: ResolvedProverSigner;
  readonly prepared: WithdrawalMistagPreparedEvidence;
  readonly threadOutRef: string;
  readonly referenceScriptUtxo: UTxO;
  /** Required published witness reference scripts for this transaction. */
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}) => {
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    family: WITHDRAWAL_MISTAG_CATEGORY_LABEL,
    categoryId: FRAUD_PROOF_CATALOGUE_CATEGORY_IDS.withdrawalMistag,
    lucid,
    contracts,
    stepIndex: 4,
    threadOutRef,
  });
  if (threadUtxo.datum == null)
    throw withdrawalMistagError("step 05 has no datum");
  const datum = Data.from(threadUtxo.datum, WithdrawalMistagStep05Datum);
  const expected = withdrawalMistagStates(prepared)[4];
  if (
    datum.fraud_prover !== signer.paymentKeyHash ||
    datum.data === null ||
    Data.to(datum, WithdrawalMistagStep05Datum) !==
      Data.to(
        { fraud_prover: signer.paymentKeyHash, data: expected },
        WithdrawalMistagStep05Datum,
      )
  ) {
    throw withdrawalMistagError(
      "step 05 datum does not match prepared evidence/prover",
    );
  }
  if (expected.claimed_valid === expected.actual_valid) {
    throw withdrawalMistagError("honestly tagged withdrawal cannot finalize");
  }

  const funding = await fundStep(lucid, { signer });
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
        readonly fraudMintIndex: bigint;
      }
    | undefined;
  let threadMintIndex: bigint | undefined;
  const spendRedeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, withdrawalMistagStepLabel(4));
    layout = {
      inputIndex: requireInputIndex(
        ctx,
        threadUtxo,
        withdrawalMistagStepLabel(4),
      ),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        outputMatches,
        "withdrawal-mistag fraud token output",
      ),
      fraudMintIndex: requireMintRedeemerIndex(
        ctx,
        contracts.fraudProof.policyId,
        "withdrawal-mistag fraud mint",
      ),
    };
    return Data.to(
      {
        Continue: [
          {
            input_index: layout.inputIndex,
            output_index: layout.outputIndex,
            fraud_proof_mint_redeemer_index: layout.fraudMintIndex,
          },
        ],
      },
      WithdrawalMistagStep05SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const threadBurnRedeemer = ((ctx) => {
    requireOwnMintPurpose(
      ctx,
      contracts.computationThread.policyId,
      "thread burn",
    );
    return Data.to(
      { Success: { burning_token_asset_name: threadToken.assetName } },
      FraudProofComputationThreadRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const fraudMintRedeemer = ((ctx) => {
    requireOwnMintPurpose(ctx, contracts.fraudProof.policyId, "fraud mint");
    threadMintIndex = requireMintRedeemerIndex(
      ctx,
      contracts.computationThread.policyId,
      "thread burn",
    );
    return Data.to(
      {
        computation_thread_token_asset_name: threadToken.assetName,
        computation_thread_mint_redeemer_index: threadMintIndex,
      },
      FraudProofTokenMintRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const computationThreadMintCarriage = witnessMintingPolicyCarriage({
    script: contracts.computationThread.mintingScript,
    referenceUtxo: witnessReferenceScripts?.computationThreadMint,
    label: "withdrawal-mistag step 05 computation-thread mint",
  });
  const fraudProofMintCarriage = witnessMintingPolicyCarriage({
    script: contracts.fraudProof.mintingScript,
    referenceUtxo: witnessReferenceScripts?.fraudProofMint,
    label: "withdrawal-mistag step 05 fraud-proof mint",
  });
  const referenceInputs = [
    requireLinearFaultReferenceScript({
      family: WITHDRAWAL_MISTAG_CATEGORY_LABEL,
      utxo: referenceScriptUtxo,
      expectedScriptHash: contracts.steps[4].spendingScriptHash,
      stepIndex: 4,
    }),
    ...computationThreadMintCarriage.referenceInputs,
    ...fraudProofMintCarriage.referenceInputs,
  ];
  const base = funding.tx
    .collectFrom([threadUtxo], spendRedeemer)
    .mintAssets({ [threadToken.unit]: -1n }, threadBurnRedeemer)
    .mintAssets({ [fraudProofUnit]: 1n }, fraudMintRedeemer)
    .pay.ToContract(
      contracts.fraudProof.spendingScriptAddress,
      { kind: "inline", value: fraudProofDatum },
      { lovelace: threadUtxo.assets.lovelace ?? 0n, [fraudProofUnit]: 1n },
    );
  const tx = fraudProofMintCarriage.attach(
    computationThreadMintCarriage.attach(base.readFrom(referenceInputs)),
  );
  const signed = await completeStep(tx, funding);
  if (layout === undefined || threadMintIndex === undefined) {
    throw withdrawalMistagError(
      "transaction builder did not resolve final layout",
    );
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof withdrawal-mistag step-05",
        utxo: referenceScriptUtxo,
        expectedScript: contracts.steps[4].spendingScript,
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
    threadOutRef,
    fraudProofOutRef: `${transaction.txHash}#${layout.outputIndex.toString()}`,
    fraudProofUnit,
    fraudProofAssetName: threadToken.assetName,
    inputIndex: Number(layout.inputIndex),
    outputIndex: Number(layout.outputIndex),
    computationThreadMintRedeemerIndex: Number(threadMintIndex),
    fraudProofMintRedeemerIndex: Number(layout.fraudMintIndex),
  };
};
