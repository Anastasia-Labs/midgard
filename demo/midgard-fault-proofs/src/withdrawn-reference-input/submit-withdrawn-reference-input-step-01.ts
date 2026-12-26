/**
 * `withdrawn-reference-input` step-01 submitter.
 *
 * Thread state carries the §2.5 anchor — the disputed transaction's **id**.
 * Step-02 re-opens field 1 through the §8.8 door, which keeps field 1
 * distinguishable from field 0: plain hashing gives equal item lists equal
 * commitments, while the opening's field position supplies the distinction.
 *
 * Structurally this uses the established native transaction-root inclusion
 * path plus singleton hub-oracle and state-queue reference inputs. Its next
 * state forwards the bad transaction id and the header's counted withdrawals
 * commitment.
 *
 * Nothing in the prepared JSON is trusted. Before a transaction is built this
 * module re-derives, from the **on-chain** state-queue block header, the counted
 * `transactions_root` over the supplied raw PHAS root and the header's own
 * `l2TransactionCount`, and requires it to equal the committed
 * `transactionsRoot`. The bad transaction is re-decoded from its canonical
 * compact CBOR and its canonical id recomputed, so the `bad_tx_id` forwarded
 * to step 02 is derived from committed bytes rather than a prepared field.
 *
 * Proof carriage: this family's on-chain step-01 args use
 * `NativeTxInclusionCarriage` (`RedeemerCarriedInclusion` or
 * `PublishedChunkInclusion`), matching `WithdrawnInput.hs` (`nativeTxStep`)
 * and `submit-withdrawn-input-step-01.ts`.
 */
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
  WithdrawnReferenceInputStep01CarriedSpendRedeemer,
  WithdrawnReferenceInputStep02Datum,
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
  WITHDRAWN_REFERENCE_INPUT_CATEGORY_LABEL,
  type WithdrawnReferenceInputContracts,
} from "./contracts.js";
import { withdrawnReferenceInputSubmitError } from "./submit-common.js";

// The withdrawn-reference-input proof commits the bad transaction by the node's native
// transaction root (the same inclusion path as double-spend and
// non-existent-input), so the tx-inclusion material is identical to
// `submit-step-01`'s and to what `prepareWithdrawnReferenceInputV1` returns.
export type WithdrawnReferenceInputStep01TxInclusion = SubmitStep01TxInclusion;

export type WithdrawnReferenceInputStep01Build = {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly walletSource: string;
  readonly proverAddress: string;
  readonly fraudProver: string;
  readonly threadOutRef: string;
  readonly nextThreadOutRef: string;
  readonly stateQueueBlockOutRef: string;
  readonly fraudulentHeaderHash: string;
  readonly computationThreadPolicyId: string;
  readonly computationThreadAssetName: string;
  readonly computationThreadUnit: string;
  readonly firstStepAddress: string;
  readonly secondStepAddress: string;
  /**
   * The §2.5 anchor this step wrote into thread state — what step-02 reads back
   * and opens field 1 against.
   */
  readonly badTxId: string;
  readonly blocksWithdrawalsRoot: string;
  readonly blocksWithdrawalCount: bigint;
  readonly inputIndex: number;
  readonly outputIndex: number;
  readonly hubOracleRefInputIndex: number;
  readonly stateQueueNodeRefInputIndex: number;
  readonly referenceScriptOutRef: string;
};

type WithdrawnReferenceInputStep01Layout = {
  readonly inputIndex: bigint;
  readonly outputIndex: bigint;
  readonly hubOracleRefInputIndex: bigint;
  readonly stateQueueNodeRefInputIndex: bigint;
};

export const buildWithdrawnReferenceInputStep01 = async ({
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
  readonly contracts: WithdrawnReferenceInputContracts;
  readonly categoryId: string;
  readonly network: Network;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly stateQueueBlockOutRef: string;
  readonly txInclusion: WithdrawnReferenceInputStep01TxInclusion;
  /** Present -> `PublishedChunkInclusion` via `mpf_chunked_verify`; absent -> `RedeemerCarriedInclusion`. */
  readonly publishedProofChunks?: readonly PublishedProofChunk[];
  readonly referenceScriptUtxo: UTxO;
  readonly witnessReferenceScripts: FaultProofWitnessReferenceScripts;
}): Promise<WithdrawnReferenceInputStep01Build> => {
  const steps = contracts.steps;
  const [{ threadUtxo, threadToken }, hubOracleUtxo, stateQueueBlockUtxo] =
    await Promise.all([
      requireLinearFaultThreadUtxo({
        family: WITHDRAWN_REFERENCE_INPUT_CATEGORY_LABEL,
        lucid,
        contracts,
        categoryId,
        stepIndex: 0,
        threadOutRef,
      }),
      requireSingletonUtxo({
        lucid,
        address: credentialToAddress(
          network,
          scriptHashToCredential(contracts.hubOraclePolicyId),
        ),
        unit: toUnit(contracts.hubOraclePolicyId, HUB_ORACLE_ASSET_NAME),
        label: "hub oracle",
      }),
      fetchUtxoByOutRef({
        lucid,
        outRef: parseOutRef(
          stateQueueBlockOutRef,
          "--state-queue-block-out-ref",
        ),
        label: "state-queue block UTxO",
      }),
    ]);
  requireInitialStepDatum({ threadUtxo, signer });
  const stateQueueHeaderHash = resolveFraudulentHeaderHash({
    stateQueuePolicyId: contracts.stateQueuePolicyId,
    fraudulentBlockUtxo: stateQueueBlockUtxo,
  });
  if (stateQueueHeaderHash !== threadToken.fraudulentHeaderHash) {
    throw withdrawnReferenceInputSubmitError(
      `State-queue block header hash ${stateQueueHeaderHash} does not match computation-thread header hash ${threadToken.fraudulentHeaderHash}.`,
    );
  }

  const stateQueueNodeView = await Effect.runPromise(
    getLinkedListNodeViewFromUTxO(stateQueueBlockUtxo),
  );
  const header = await Effect.runPromise(
    getHeaderFromStateQueueDatum(stateQueueNodeView),
  );
  const countedTransactionsRoot = await Effect.runPromise(
    commitCountedRootProgram({
      domain: ROOT_DOMAINS.transactionsV1,
      phasRoot: txInclusion.transactionsPhasRoot,
      count: header.l2TransactionCount,
    }),
  );
  if (countedTransactionsRoot !== header.transactionsRoot) {
    throw withdrawnReferenceInputSubmitError(
      `--tx-inclusion.transactionsPhasRoot does not open the committed transactions_root: derived=${countedTransactionsRoot}, header=${header.transactionsRoot}.`,
    );
  }

  requireNativeTxMatchesCompactCbor(txInclusion);
  // §2.5's anchor, read off the compact structure the block's
  // `transactions_root` committed — the only provenance `BodyAnchor` accepts.
  const badTxId = txInclusion.nativeTxId;

  const stepReference = requireLinearFaultReferenceScript({
    family: WITHDRAWN_REFERENCE_INPUT_CATEGORY_LABEL,
    utxo: referenceScriptUtxo,
    expectedScriptHash: steps[0].spendingScriptHash,
    stepIndex: 0,
  });
  const chunks = publishedProofChunks ?? [];
  const inclusionCarriage = prepareNativeTxInclusionCarriage({
    blueprint,
    network,
    txInclusion,
    publishedProofChunks: chunks,
    witnessReferenceScripts,
    label: "withdrawn-reference-input step 01",
    baseReferenceInputs: [hubOracleUtxo, stateQueueBlockUtxo, stepReference],
  });
  const step02Datum = Data.to(
    {
      fraud_prover: signer.paymentKeyHash,
      data: {
        bad_tx_id: badTxId,
        blocks_withdrawals_root: header.withdrawalsRoot,
        blocks_withdrawal_count: header.withdrawalCount,
      },
    },
    WithdrawnReferenceInputStep02Datum,
  );
  const step02OutputMatches = computationThreadOutputPredicate({
    address: steps[1].spendingScriptAddress,
    datum: step02Datum,
    unit: threadToken.unit,
  });
  let resolvedLayout: WithdrawnReferenceInputStep01Layout | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(
      ctx,
      threadUtxo,
      "withdrawn-reference-input step 01",
    );
    const layout: WithdrawnReferenceInputStep01Layout = {
      inputIndex: requireInputIndex(
        ctx,
        threadUtxo,
        "withdrawn-reference-input step 01",
      ),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        step02OutputMatches,
        "withdrawn-reference-input step 01 output",
      ),
      hubOracleRefInputIndex: requireReferenceInputIndex(
        ctx,
        hubOracleUtxo,
        "withdrawn-reference-input step 01 hub oracle",
      ),
      stateQueueNodeRefInputIndex: requireReferenceInputIndex(
        ctx,
        stateQueueBlockUtxo,
        "withdrawn-reference-input step 01 state-queue node",
      ),
    };
    resolvedLayout = layout;
    return Data.to(
      {
        Continue: [
          inclusionCarriage.redeemer(ctx, {
            input_index: layout.inputIndex,
            output_index: layout.outputIndex,
            hub_ref_input_index: layout.hubOracleRefInputIndex,
            state_queue_node_ref_input_index:
              layout.stateQueueNodeRefInputIndex,
          }),
        ],
      },
      WithdrawnReferenceInputStep01CarriedSpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const threadAssets = {
    lovelace: threadUtxo.assets.lovelace ?? 0n,
    [threadToken.unit]: 1n,
  };

  const funding = await fundStep(lucid, {
    signer,
    excluding: chunks.map(({ utxo }) => utxo),
  });
  const base = funding.tx
    .collectFrom([threadUtxo], redeemer)
    .readFrom(inclusionCarriage.referenceInputs)
    .pay.ToContract(
      steps[1].spendingScriptAddress,
      { kind: "inline", value: step02Datum },
      threadAssets,
    );

  const signed = await completeStep(
    inclusionCarriage.attachWithdrawal(base),
    funding,
  );
  if (resolvedLayout === undefined) {
    throw withdrawnReferenceInputSubmitError(
      "BuildTxWithRedeemer did not resolve withdrawn-reference-input step 01 layout.",
    );
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof withdrawn-reference-input step-01",
        utxo: referenceScriptUtxo,
        expectedScript: contracts.steps[0].spendingScript,
      },
      ...inclusionCarriage.referenceScriptCandidates,
    ],
  });

  return {
    transaction,
    walletSource: signer.source,
    proverAddress: signer.address,
    fraudProver: signer.paymentKeyHash,
    threadOutRef,
    nextThreadOutRef: `${transaction.txHash}#${resolvedLayout.outputIndex.toString()}`,
    stateQueueBlockOutRef,
    fraudulentHeaderHash: threadToken.fraudulentHeaderHash,
    computationThreadPolicyId: contracts.computationThread.policyId,
    computationThreadAssetName: threadToken.assetName,
    computationThreadUnit: threadToken.unit,
    firstStepAddress: steps[0].spendingScriptAddress,
    secondStepAddress: steps[1].spendingScriptAddress,
    badTxId,
    blocksWithdrawalsRoot: header.withdrawalsRoot,
    blocksWithdrawalCount: header.withdrawalCount,
    inputIndex: Number(resolvedLayout.inputIndex),
    outputIndex: Number(resolvedLayout.outputIndex),
    hubOracleRefInputIndex: Number(resolvedLayout.hubOracleRefInputIndex),
    stateQueueNodeRefInputIndex: Number(
      resolvedLayout.stateQueueNodeRefInputIndex,
    ),
    referenceScriptOutRef: `${stepReference.txHash}#${stepReference.outputIndex.toString()}`,
  };
};
