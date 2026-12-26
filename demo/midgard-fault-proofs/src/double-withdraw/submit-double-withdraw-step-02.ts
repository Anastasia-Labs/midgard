import {
  getHeaderFromStateQueueDatum,
  getLinkedListNodeViewFromUTxO,
  HUB_ORACLE_ASSET_NAME,
  requireInputIndex,
  requireMintRedeemerIndex,
  requireOwnMintPurpose,
  requireOwnSpendPurpose,
  requireReferenceInputIndex,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  DoubleWithdrawStep02CarriedSpendRedeemer,
  DoubleWithdrawStep02Datum,
  DoubleWithdrawStep02SpendRedeemer,
  type DoubleWithdrawStep02State,
  FraudProofComputationThreadRedeemer,
  FraudProofTokenDatum,
  FraudProofTokenMintRedeemer,
  isDoubleWithdrawFault,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  credentialToAddress,
  Data,
  type LucidEvolution,
  type Network,
  scriptHashToCredential,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  requireLinearFaultReferenceScript,
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import {
  fetchUtxoByOutRef,
  parseOutRef,
  requireSingletonUtxo,
  type ResolvedProverSigner,
  resolveFraudulentHeaderHash,
} from "../runtime.js";
import { completeStep, fundStep } from "../step-completion.js";
import { finishStep } from "../step-completion.js";
import { outputWithDatumAndUnitPredicate, uniqueUtxos } from "../tx-layout.js";
import {
  type FaultProofWitnessReferenceScripts,
  witnessMintingPolicyCarriage,
} from "../witness-reference-scripts.js";
import { type LocallyEvaluatedTransaction } from "../workflow/transaction-boundary.js";
import {
  DOUBLE_WITHDRAW_CATEGORY_LABEL,
  type DoubleWithdrawContracts,
} from "./contracts.js";
import {
  buildDoubleWithdrawStructuredEvidenceTree,
  type DoubleWithdrawMembershipCarriageMode,
  doubleWithdrawSubmitError,
  resolveDoubleWithdrawStructuredEvidence,
} from "./submit-common.js";
import {
  deriveDoubleWithdrawMembership,
  type SubmitDoubleWithdrawInclusion,
} from "./submit-double-withdraw-step-01.js";

export const assertDoubleWithdrawFinalizable = ({
  state,
  fraudulentHeaderHash,
  second,
}: {
  readonly state: DoubleWithdrawStep02State;
  readonly fraudulentHeaderHash: string;
  readonly second: Parameters<typeof isDoubleWithdrawFault>[1];
}): void => {
  if (state.challenged_header_hash !== fraudulentHeaderHash) {
    throw doubleWithdrawSubmitError(
      `step-02 state names ${state.challenged_header_hash}, but the thread names ${fraudulentHeaderHash}.`,
    );
  }
  if (!isDoubleWithdrawFault(state, second)) {
    throw doubleWithdrawSubmitError(
      "step-02 refuses to finalize: the second leaf is identical, drains a different L2 outref, or is not payable.",
    );
  }
};

export type DoubleWithdrawStep02Build = {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly fraudProofOutRef: string;
  readonly fraudulentHeaderHash: string;
  readonly computationThreadUnit: string;
  readonly fraudProofUnit: string;
  readonly fraudProofAddress: string;
  readonly secondStepAddress: string;
  readonly inputIndex: number;
  readonly outputIndex: number;
  readonly computationThreadMintRedeemerIndex: number;
  readonly fraudProofMintRedeemerIndex: number;
};

export const buildDoubleWithdrawStep02 = async ({
  lucid,
  contracts,
  categoryId,
  network,
  signer,
  threadOutRef,
  stateQueueBlockOutRef,
  inclusion,
  evidenceReferences,
  membershipCarriageMode,
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: DoubleWithdrawContracts;
  readonly categoryId: string;
  readonly network: Network;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly stateQueueBlockOutRef: string;
  readonly inclusion: SubmitDoubleWithdrawInclusion;
  /** Published `StructuredDataCarriage` inline-datum UTxOs; when present, step-02 sends `StructuredEvidence`. */
  readonly evidenceReferences?: readonly UTxO[];
  /** Optional inline envelope selector when `evidenceReferences` is omitted (`"bare"` by default). */
  readonly membershipCarriageMode?: DoubleWithdrawMembershipCarriageMode;
  readonly referenceScriptUtxo: UTxO;
  /** Required published witness reference scripts for this transaction. */
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}): Promise<DoubleWithdrawStep02Build> => {
  const [{ threadUtxo, threadToken }, hubOracleUtxo, stateQueueBlockUtxo] =
    await Promise.all([
      requireLinearFaultThreadUtxo({
        family: DOUBLE_WITHDRAW_CATEGORY_LABEL,
        lucid,
        contracts,
        categoryId,
        stepIndex: 1,
        threadOutRef,
      }),
      requireSingletonUtxo({
        lucid,
        address: credentialToAddress(
          network,
          scriptHashToCredential(contracts.hubOraclePolicyId),
        ),
        unit: toUnit(contracts.hubOraclePolicyId, HUB_ORACLE_ASSET_NAME),
        label: "double-withdraw step-02 hub oracle",
      }),
      fetchUtxoByOutRef({
        lucid,
        outRef: parseOutRef(
          stateQueueBlockOutRef,
          "--state-queue-block-out-ref",
        ),
        label: "double-withdraw step-02 state-queue block",
      }),
    ]);
  const state = requireLinearFaultStepState({
    family: DOUBLE_WITHDRAW_CATEGORY_LABEL,
    threadUtxo,
    signer,
    schema: DoubleWithdrawStep02Datum,
    stepIndex: 1,
  });
  const stateQueueHeaderHash = resolveFraudulentHeaderHash({
    stateQueuePolicyId: contracts.stateQueuePolicyId,
    fraudulentBlockUtxo: stateQueueBlockUtxo,
  });
  if (stateQueueHeaderHash !== threadToken.fraudulentHeaderHash) {
    throw doubleWithdrawSubmitError(
      `state-queue header ${stateQueueHeaderHash} does not match thread ${threadToken.fraudulentHeaderHash}.`,
    );
  }
  const node = await Effect.runPromise(
    getLinkedListNodeViewFromUTxO(stateQueueBlockUtxo),
  );
  const header = await Effect.runPromise(getHeaderFromStateQueueDatum(node));
  const { committedWithdrawal } = await deriveDoubleWithdrawMembership({
    header,
    inclusion,
  });
  assertDoubleWithdrawFinalizable({
    state,
    fraudulentHeaderHash: threadToken.fraudulentHeaderHash,
    second: committedWithdrawal,
  });
  const structuredPlan = resolveDoubleWithdrawStructuredEvidence({
    membership: committedWithdrawal,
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
        inputIndex: bigint;
        outputIndex: bigint;
        hubOracleRefInputIndex: bigint;
        stateQueueNodeRefInputIndex: bigint;
        fraudProofMintRedeemerIndex: bigint;
      }
    | undefined;
  let computationThreadMintRedeemerIndex: bigint | undefined;
  const spendRedeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, "double-withdraw step-02");
    layout = {
      inputIndex: requireInputIndex(ctx, threadUtxo, "double-withdraw step-02"),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        outputMatches,
        "double-withdraw step-02 fraud-proof output",
      ),
      hubOracleRefInputIndex: requireReferenceInputIndex(
        ctx,
        hubOracleUtxo,
        "double-withdraw step-02 hub oracle",
      ),
      stateQueueNodeRefInputIndex: requireReferenceInputIndex(
        ctx,
        stateQueueBlockUtxo,
        "double-withdraw step-02 state-queue node",
      ),
      fraudProofMintRedeemerIndex: requireMintRedeemerIndex(
        ctx,
        contracts.fraudProof.policyId,
        "double-withdraw step-02 fraud-proof mint",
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
              hub_ref_input_index: layout.hubOracleRefInputIndex,
              state_queue_node_ref_input_index:
                layout.stateQueueNodeRefInputIndex,
              committed_withdrawal: {
                StructuredEvidence: {
                  tree: buildDoubleWithdrawStructuredEvidenceTree({
                    planned: structuredPlan,
                    evidenceReferences,
                    ctx,
                    stepLabel: "double-withdraw step-02",
                  }),
                },
              },
            },
          ],
        },
        DoubleWithdrawStep02CarriedSpendRedeemer,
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
              hub_ref_input_index: layout.hubOracleRefInputIndex,
              state_queue_node_ref_input_index:
                layout.stateQueueNodeRefInputIndex,
              committed_withdrawal: {
                InlineEvidence: { value: committedWithdrawal },
              },
            },
          ],
        },
        DoubleWithdrawStep02CarriedSpendRedeemer,
      );
    }
    return Data.to(
      {
        Continue: [
          {
            input_index: layout.inputIndex,
            output_index: layout.outputIndex,
            fraud_proof_mint_redeemer_index: layout.fraudProofMintRedeemerIndex,
            hub_ref_input_index: layout.hubOracleRefInputIndex,
            state_queue_node_ref_input_index:
              layout.stateQueueNodeRefInputIndex,
            committed_withdrawal: committedWithdrawal,
          },
        ],
      },
      DoubleWithdrawStep02SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const threadBurnRedeemer = ((ctx) => {
    requireOwnMintPurpose(
      ctx,
      contracts.computationThread.policyId,
      "double-withdraw step-02 thread burn",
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
      "double-withdraw step-02 fraud-proof mint",
    );
    computationThreadMintRedeemerIndex = requireMintRedeemerIndex(
      ctx,
      contracts.computationThread.policyId,
      "double-withdraw step-02 thread burn",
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
    label: "double-withdraw step-02 computation-thread mint",
  });
  const fraudProofMintCarriage = witnessMintingPolicyCarriage({
    script: contracts.fraudProof.mintingScript,
    referenceUtxo: witnessReferenceScripts?.fraudProofMint,
    label: "double-withdraw step-02 fraud-proof mint",
  });
  const referenceInputs = uniqueUtxos([
    ...(evidenceReferences ?? []),
    hubOracleUtxo,
    stateQueueBlockUtxo,
    requireLinearFaultReferenceScript({
      family: DOUBLE_WITHDRAW_CATEGORY_LABEL,
      utxo: referenceScriptUtxo,
      expectedScriptHash: contracts.steps[1].spendingScriptHash,
      stepIndex: 1,
    }),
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
    throw doubleWithdrawSubmitError("step-02 layout was not resolved.");
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof double-withdraw step-02",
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
    fraudProofOutRef: `${transaction.txHash}#${layout.outputIndex.toString()}`,
    fraudulentHeaderHash: threadToken.fraudulentHeaderHash,
    computationThreadUnit: threadToken.unit,
    fraudProofUnit,
    fraudProofAddress: contracts.fraudProof.spendingScriptAddress,
    secondStepAddress: contracts.steps[1].spendingScriptAddress,
    inputIndex: Number(layout.inputIndex),
    outputIndex: Number(layout.outputIndex),
    computationThreadMintRedeemerIndex: Number(
      computationThreadMintRedeemerIndex,
    ),
    fraudProofMintRedeemerIndex: Number(layout.fraudProofMintRedeemerIndex),
  };
};
