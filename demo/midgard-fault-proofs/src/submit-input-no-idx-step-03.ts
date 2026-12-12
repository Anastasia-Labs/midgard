/**
 * Step-03 submitter for the no-index families, `input-no-idx` and
 * `reference-input-no-idx`; the subject names the family.
 *
 * This step forwards the *producing* transaction's §2.5 anchor to step-04,
 * which opens its field 2 through the §8.8 door. See
 * `docs/fault-proofs/decisions/0001-reference-input-field-evidence.md`.
 *
 * Re-enters the block binding for the **producing** transaction of the
 * (reference) input step 02 forwarded. Nothing in the prepared file is
 * trusted: the counted `transactions_root` is re-derived from the on-chain
 * header, the producing transaction is re-decoded from its canonical compact
 * CBOR, and its canonical id must equal the challenged item's tx id read back
 * from the on-chain step-02 datum. Only that transaction's id is forwarded.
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
  type BuildTxWithRedeemer,
  credentialToAddress,
  type LucidEvolution,
  type Network,
  scriptHashToCredential,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  type NoIdxStep03Datum,
  type NoIdxSubject,
} from "./input-no-idx-subject.js";
import { prepareNativeTxInclusionCarriage } from "./native-inclusion-carriage.js";
import { type PublishedProofChunk } from "./proof-chunk-carriage.js";
import {
  fetchUtxoByOutRef,
  outRefLabel,
  parseOutRef,
  requireSingletonUtxo,
  type ResolvedProverSigner,
  resolveFraudulentHeaderHash,
} from "./runtime.js";
import { completeStep, fundStep } from "./step-completion.js";
import { finishStep } from "./step-completion.js";
import {
  requireComputationThreadToken,
  requireNativeTxMatchesCompactCbor,
  type SubmitStep01TxInclusion,
} from "./step-support.js";
import { computationThreadOutputPredicate } from "./tx-layout.js";
import {
  type FaultProofWitnessReferenceScripts,
  witnessSpendingValidatorCarriage,
} from "./witness-reference-scripts.js";
import { type LocallyEvaluatedTransaction } from "./workflow/transaction-boundary.js";

export type NoIdxStep03Build = {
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
  readonly thirdStepAddress: string;
  readonly fourthStepAddress: string;
  /**
   * The §2.5 anchor this step forwards to step-04 — the *producing*
   * transaction's id. Step-04 opens its field 2 through the §8.8 door from it.
   */
  readonly producingTxId: string;
  /** The output index of the challenged (reference) input. */
  readonly badInputOutputIndex: number;
  readonly inputIndex: number;
  readonly outputIndex: number;
  readonly hubOracleRefInputIndex: number;
  readonly stateQueueNodeRefInputIndex: number;
};

type NoIdxStep03Layout = {
  readonly inputIndex: bigint;
  readonly outputIndex: bigint;
  readonly hubOracleRefInputIndex: bigint;
  readonly stateQueueNodeRefInputIndex: bigint;
};

const requireBadItem = ({
  subject,
  threadUtxo,
  signer,
}: {
  readonly subject: NoIdxSubject;
  readonly threadUtxo: UTxO;
  readonly signer: ResolvedProverSigner;
}): NonNullable<NoIdxStep03Datum["badItem"]> => {
  if (threadUtxo.datum == null) {
    throw new Error(`Thread UTxO ${outRefLabel(threadUtxo)} is missing datum.`);
  }
  const { fraudProver, badItem } = subject.readStep03Datum(threadUtxo.datum);
  if (fraudProver !== signer.paymentKeyHash) {
    throw new Error(
      `Thread UTxO fraud_prover ${fraudProver} does not match prover signer ${signer.paymentKeyHash}.`,
    );
  }
  if (badItem === null) {
    const label = subject.label[0].toUpperCase() + subject.label.slice(1);
    throw new Error(
      `${label} step 03 input datum must carry the challenged ${subject.item}.`,
    );
  }
  return badItem;
};

export const buildNoIdxStep03 = async ({
  subject,
  lucid,
  blueprint,
  deploymentInfo,
  network,
  signer,
  threadOutRef,
  stateQueueBlockOutRef,
  txInclusion,
  publishedProofChunks,
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly subject: NoIdxSubject;
  readonly lucid: LucidEvolution;
  readonly blueprint: unknown;
  readonly deploymentInfo: unknown;
  readonly network: Network;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly stateQueueBlockOutRef: string;
  readonly txInclusion: SubmitStep01TxInclusion;
  readonly publishedProofChunks?: readonly PublishedProofChunk[];
  /** The mandatory published step-03 reference script. */
  readonly referenceScriptUtxo?: UTxO;
  /** Required published witness reference scripts for this transaction. */
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}): Promise<NoIdxStep03Build> => {
  const {
    categoryId,
    hubOraclePolicyId,
    stateQueuePolicyId,
    computationThreadPolicyId,
    chain,
  } = await subject.resolveDeployment({ blueprint, deploymentInfo, network });
  const { label } = subject;

  const [threadUtxo, hubOracleUtxo, stateQueueBlockUtxo] = await Promise.all([
    fetchUtxoByOutRef({
      lucid,
      outRef: parseOutRef(threadOutRef, "--thread-out-ref"),
      label: `${label} step-03 computation-thread UTxO`,
    }),
    requireSingletonUtxo({
      lucid,
      address: credentialToAddress(
        network,
        scriptHashToCredential(hubOraclePolicyId),
      ),
      unit: toUnit(hubOraclePolicyId, HUB_ORACLE_ASSET_NAME),
      label: "hub oracle",
    }),
    fetchUtxoByOutRef({
      lucid,
      outRef: parseOutRef(stateQueueBlockOutRef, "--state-queue-block-out-ref"),
      label: "state-queue block UTxO",
    }),
  ]);
  if (threadUtxo.address !== chain.steps[2].spendingScriptAddress) {
    throw new Error(
      `Thread UTxO ${outRefLabel(threadUtxo)} is not locked at ${label} step 03.`,
    );
  }
  const threadToken = requireComputationThreadToken({
    utxo: threadUtxo,
    computationThreadPolicyId,
    categoryId,
    categoryLabel: label,
  });
  const badItem = requireBadItem({ subject, threadUtxo, signer });
  const stateQueueHeaderHash = resolveFraudulentHeaderHash({
    stateQueuePolicyId,
    fraudulentBlockUtxo: stateQueueBlockUtxo,
  });
  if (stateQueueHeaderHash !== threadToken.fraudulentHeaderHash) {
    throw new Error(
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
    throw new Error(
      `--tx-inclusion.transactionsPhasRoot does not open the committed transactions_root: derived=${countedTransactionsRoot}, header=${header.transactionsRoot}.`,
    );
  }

  requireNativeTxMatchesCompactCbor(txInclusion);
  if (txInclusion.nativeTxId !== badItem.txId) {
    throw new Error(
      `--tx-inclusion is transaction ${txInclusion.nativeTxId}, but the thread challenges ${subject.challenged} produced by ${badItem.txId}.`,
    );
  }
  // §2.5's anchor for the producing transaction, read off the compact structure
  // the block's `transactions_root` committed.
  const producingTxId = txInclusion.nativeTxId;

  const chunks = publishedProofChunks ?? [];
  const funding = await fundStep(lucid, {
    signer,
    excluding: chunks.map(({ utxo }) => utxo),
  });
  const stepScriptCarriage = witnessSpendingValidatorCarriage({
    script: chain.steps[2].spendingScript,
    referenceUtxo: referenceScriptUtxo,
    label: `${label} step 03 validator`,
  });
  const inclusionCarriage = prepareNativeTxInclusionCarriage({
    blueprint,
    network,
    txInclusion,
    publishedProofChunks: chunks,
    witnessReferenceScripts,
    label: `${label} step 03`,
    baseReferenceInputs: [
      hubOracleUtxo,
      stateQueueBlockUtxo,
      ...stepScriptCarriage.referenceInputs,
    ],
  });
  const step04Datum = subject.step04Datum(
    signer.paymentKeyHash,
    badItem,
    producingTxId,
  );
  const step04OutputMatches = computationThreadOutputPredicate({
    address: chain.steps[3].spendingScriptAddress,
    datum: step04Datum,
    unit: threadToken.unit,
  });
  let resolvedLayout: NoIdxStep03Layout | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, `${label} step 03`);
    const layout: NoIdxStep03Layout = {
      inputIndex: requireInputIndex(ctx, threadUtxo, `${label} step 03`),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        step04OutputMatches,
        `${label} step 03 output`,
      ),
      hubOracleRefInputIndex: requireReferenceInputIndex(
        ctx,
        hubOracleUtxo,
        `${label} step 03 hub oracle`,
      ),
      stateQueueNodeRefInputIndex: requireReferenceInputIndex(
        ctx,
        stateQueueBlockUtxo,
        `${label} step 03 state-queue node`,
      ),
    };
    resolvedLayout = layout;
    return subject.step03Redeemer(
      inclusionCarriage.redeemer(ctx, {
        input_index: layout.inputIndex,
        output_index: layout.outputIndex,
        hub_ref_input_index: layout.hubOracleRefInputIndex,
        state_queue_node_ref_input_index: layout.stateQueueNodeRefInputIndex,
      }),
    );
  }) satisfies BuildTxWithRedeemer;
  const threadAssets = {
    lovelace: threadUtxo.assets.lovelace ?? 0n,
    [threadToken.unit]: 1n,
  };

  const tx = funding.tx
    .collectFrom([threadUtxo], redeemer)
    .readFrom(inclusionCarriage.referenceInputs)
    .pay.ToContract(
      chain.steps[3].spendingScriptAddress,
      { kind: "inline", value: step04Datum },
      threadAssets,
    );
  const completedTx = inclusionCarriage.attachWithdrawal(
    stepScriptCarriage.attach(tx),
  );

  const signed = await completeStep(completedTx, funding);
  if (resolvedLayout === undefined) {
    throw new Error(
      `BuildTxWithRedeemer did not resolve ${label} step 03 layout.`,
    );
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: `V1 fraud-proof ${subject.scriptRole} step-03`,
        utxo: referenceScriptUtxo,
        expectedScript: chain.steps[2].spendingScript,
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
    computationThreadPolicyId,
    computationThreadAssetName: threadToken.assetName,
    computationThreadUnit: threadToken.unit,
    thirdStepAddress: chain.steps[2].spendingScriptAddress,
    fourthStepAddress: chain.steps[3].spendingScriptAddress,
    producingTxId,
    badInputOutputIndex: Number(badItem.outputIndex),
    inputIndex: Number(resolvedLayout.inputIndex),
    outputIndex: Number(resolvedLayout.outputIndex),
    hubOracleRefInputIndex: Number(resolvedLayout.hubOracleRefInputIndex),
    stateQueueNodeRefInputIndex: Number(
      resolvedLayout.stateQueueNodeRefInputIndex,
    ),
  };
};
