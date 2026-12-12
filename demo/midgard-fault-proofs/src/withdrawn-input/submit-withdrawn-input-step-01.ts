import {
  commitCountedRootProgram,
  getHeaderFromStateQueueDatum,
  getLinkedListNodeViewFromUTxO,
  HUB_ORACLE_ASSET_NAME,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireReferenceInputIndex,
  requireUniqueOutputIndex,
  ROOT_DOMAINS,
} from "@al-ft/midgard-sdk/core";
import {
  WithdrawnInputStep01SpendRedeemer,
  WithdrawnInputStep02Datum,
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
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { prepareNativeTxInclusionCarriage } from "../native-inclusion-carriage.js";
import { type PublishedProofChunk } from "../proof-chunk-carriage.js";
import {
  fetchUtxoByOutRef,
  parseOutRef,
  requireSingletonUtxo,
  type ResolvedProverSigner,
  resolveFraudulentHeaderHash,
} from "../runtime.js";
import { completeStep, fundStep } from "../step-completion.js";
import { finishStep } from "../step-completion.js";
import {
  requireInitialStepDatum,
  requireNativeTxMatchesCompactCbor,
  type SubmitStep01TxInclusion,
} from "../step-support.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import { type LocallyEvaluatedTransaction } from "../workflow/transaction-boundary.js";
import {
  WITHDRAWN_INPUT_CATEGORY_LABEL,
  type WithdrawnInputContracts,
} from "./contracts.js";
import { withdrawnInputSubmitError } from "./submit-common.js";

export type WithdrawnInputStep01Build = {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly nextThreadOutRef: string;
  readonly secondStepAddress: string;
  readonly fraudulentHeaderHash: string;
  readonly badTxId: string;
  readonly withdrawalsRoot: string;
  readonly withdrawalCount: bigint;
  readonly computationThreadUnit: string;
};

export const buildWithdrawnInputStep01 = async ({
  lucid,
  blueprint,
  contracts,
  categoryId,
  network,
  signer,
  threadOutRef,
  stateQueueBlockOutRef,
  txInclusion,
  publishedProofChunks,
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly blueprint: unknown;
  readonly contracts: WithdrawnInputContracts;
  readonly categoryId: string;
  readonly network: Network;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly stateQueueBlockOutRef: string;
  readonly txInclusion: SubmitStep01TxInclusion;
  readonly publishedProofChunks?: readonly PublishedProofChunk[];
  readonly referenceScriptUtxo: UTxO;
  readonly witnessReferenceScripts: FaultProofWitnessReferenceScripts;
}): Promise<WithdrawnInputStep01Build> => {
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    family: WITHDRAWN_INPUT_CATEGORY_LABEL,
    lucid,
    contracts,
    categoryId,
    stepIndex: 0,
    threadOutRef,
  });
  requireInitialStepDatum({ threadUtxo, signer });
  const stepReference = requireLinearFaultReferenceScript({
    family: WITHDRAWN_INPUT_CATEGORY_LABEL,
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[0].spendingScriptHash,
    stepIndex: 0,
  });
  const stateQueueBlockUtxo = await fetchUtxoByOutRef({
    lucid,
    outRef: parseOutRef(stateQueueBlockOutRef, "--state-queue-block-out-ref"),
    label: `${WITHDRAWN_INPUT_CATEGORY_LABEL} state-queue block`,
  });
  const hubOracleUtxo = await requireSingletonUtxo({
    lucid,
    address: credentialToAddress(
      network,
      scriptHashToCredential(contracts.hubOraclePolicyId),
    ),
    unit: toUnit(contracts.hubOraclePolicyId, HUB_ORACLE_ASSET_NAME),
    label: `${WITHDRAWN_INPUT_CATEGORY_LABEL} hub oracle`,
  });
  const headerHash = resolveFraudulentHeaderHash({
    stateQueuePolicyId: contracts.stateQueuePolicyId,
    fraudulentBlockUtxo: stateQueueBlockUtxo,
  });
  if (headerHash !== threadToken.fraudulentHeaderHash) {
    throw withdrawnInputSubmitError(
      `state-queue header ${headerHash} does not match thread header ${threadToken.fraudulentHeaderHash}.`,
    );
  }
  requireNativeTxMatchesCompactCbor(txInclusion);
  const nodeView = await Effect.runPromise(
    getLinkedListNodeViewFromUTxO(stateQueueBlockUtxo),
  );
  const header = await Effect.runPromise(
    getHeaderFromStateQueueDatum(nodeView),
  );
  const derivedTransactionsRoot = await Effect.runPromise(
    commitCountedRootProgram({
      domain: ROOT_DOMAINS.transactionsV1,
      phasRoot: txInclusion.transactionsPhasRoot,
      count: header.l2TransactionCount,
    }),
  );
  if (derivedTransactionsRoot !== header.transactionsRoot) {
    throw withdrawnInputSubmitError(
      `transactions PHAS root derives ${derivedTransactionsRoot}, not header root ${header.transactionsRoot}.`,
    );
  }

  const outputDatum = Data.to(
    {
      fraud_prover: signer.paymentKeyHash,
      data: {
        bad_tx_id: txInclusion.nativeTxId,
        blocks_withdrawals_root: header.withdrawalsRoot,
        blocks_withdrawal_count: header.withdrawalCount,
      },
    },
    WithdrawnInputStep02Datum,
  );
  const outputMatches = computationThreadOutputPredicate({
    address: contracts.steps[1].spendingScriptAddress,
    datum: outputDatum,
    unit: threadToken.unit,
  });
  const chunks = publishedProofChunks ?? [];
  const inclusionCarriage = prepareNativeTxInclusionCarriage({
    blueprint,
    network,
    txInclusion,
    publishedProofChunks: chunks,
    witnessReferenceScripts,
    label: `${WITHDRAWN_INPUT_CATEGORY_LABEL} step 01`,
    baseReferenceInputs: [hubOracleUtxo, stateQueueBlockUtxo, stepReference],
  });
  let layout:
    | { readonly inputIndex: bigint; readonly outputIndex: bigint }
    | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(
      ctx,
      threadUtxo,
      `${WITHDRAWN_INPUT_CATEGORY_LABEL} step 01`,
    );
    layout = {
      inputIndex: requireInputIndex(
        ctx,
        threadUtxo,
        `${WITHDRAWN_INPUT_CATEGORY_LABEL} step 01`,
      ),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        outputMatches,
        `${WITHDRAWN_INPUT_CATEGORY_LABEL} step 01 output`,
      ),
    };
    return Data.to(
      {
        Continue: [
          inclusionCarriage.redeemer(ctx, {
            input_index: layout.inputIndex,
            output_index: layout.outputIndex,
            hub_ref_input_index: requireReferenceInputIndex(
              ctx,
              hubOracleUtxo,
              `${WITHDRAWN_INPUT_CATEGORY_LABEL} hub oracle`,
            ),
            state_queue_node_ref_input_index: requireReferenceInputIndex(
              ctx,
              stateQueueBlockUtxo,
              `${WITHDRAWN_INPUT_CATEGORY_LABEL} state queue`,
            ),
          }),
        ],
      },
      WithdrawnInputStep01SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;

  const funding = await fundStep(lucid, {
    signer,
    excluding: chunks.map(({ utxo }) => utxo),
  });
  const base = funding.tx
    .collectFrom([threadUtxo], redeemer)
    .readFrom(inclusionCarriage.referenceInputs)
    .pay.ToContract(
      contracts.steps[1].spendingScriptAddress,
      { kind: "inline", value: outputDatum },
      {
        lovelace: threadUtxo.assets.lovelace ?? 0n,
        [threadToken.unit]: 1n,
      },
    );
  const signed = await completeStep(
    inclusionCarriage.attachWithdrawal(base),
    funding,
  );
  if (layout === undefined) {
    throw withdrawnInputSubmitError("step-01 layout was not resolved.");
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof withdrawn-input step-01",
        utxo: referenceScriptUtxo,
        expectedScript: contracts.steps[0].spendingScript,
      },
      ...inclusionCarriage.referenceScriptCandidates,
    ],
  });
  return {
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${layout.outputIndex.toString()}`,
    secondStepAddress: contracts.steps[1].spendingScriptAddress,
    fraudulentHeaderHash: headerHash,
    badTxId: txInclusion.nativeTxId,
    withdrawalsRoot: header.withdrawalsRoot,
    withdrawalCount: header.withdrawalCount,
    computationThreadUnit: threadToken.unit,
  };
};
