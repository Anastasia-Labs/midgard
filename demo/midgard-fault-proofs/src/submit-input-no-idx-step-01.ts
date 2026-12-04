/**
 * Step-01 submitter for the no-index families, `input-no-idx` and
 * `reference-input-no-idx`; the subject names the family.
 *
 * Thread state carries the §2.5 anchor — the disputed transaction's **id**;
 * step-02 re-opens the challenged field (0 for inputs, 1 for reference inputs)
 * through the §8.8 door from it. See
 * `docs/fault-proofs/decisions/0001-reference-input-field-evidence.md`.
 *
 * Nothing in the prepared JSON is trusted. Before a transaction is built this
 * module re-derives, from the **on-chain** state-queue block header, the
 * counted `transactions_root` over the supplied raw PHAS root and the header's
 * own `l2TransactionCount`, and requires it to equal the committed
 * `transactionsRoot`. The bad transaction is also re-decoded from its canonical
 * compact CBOR, so the id forwarded to step 02 is the transaction's own rather
 * than a prepared field.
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

import { type NoIdxSubject } from "./input-no-idx-subject.js";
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
  requireInitialStepDatum,
  requireNativeTxMatchesCompactCbor,
  type SubmitStep01TxInclusion,
} from "./step-support.js";
import { computationThreadOutputPredicate } from "./tx-layout.js";
import {
  type FaultProofWitnessReferenceScripts,
  witnessSpendingValidatorCarriage,
} from "./witness-reference-scripts.js";
import { type LocallyEvaluatedTransaction } from "./workflow/transaction-boundary.js";

export type NoIdxStep01Build = {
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
  readonly badTxId: string;
  /** The §2.5 anchor this step wrote into thread state. */
  readonly verifiedTxId: string;
  readonly inputIndex: number;
  readonly outputIndex: number;
  readonly hubOracleRefInputIndex: number;
  readonly stateQueueNodeRefInputIndex: number;
};

type NoIdxStep01Layout = {
  readonly inputIndex: bigint;
  readonly outputIndex: bigint;
  readonly hubOracleRefInputIndex: bigint;
  readonly stateQueueNodeRefInputIndex: bigint;
};

export const buildNoIdxStep01 = async ({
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
  /** The mandatory published step-01 reference script. */
  readonly referenceScriptUtxo?: UTxO;
  /** Required published witness reference scripts for this transaction. */
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}): Promise<NoIdxStep01Build> => {
  const {
    categoryId,
    hubOraclePolicyId,
    stateQueuePolicyId,
    computationThreadPolicyId,
    chain,
  } = await subject.resolveDeployment({ blueprint, deploymentInfo, network });
  const { label } = subject;

  const parsedThreadOutRef = parseOutRef(threadOutRef, "--thread-out-ref");
  const parsedStateQueueBlockOutRef = parseOutRef(
    stateQueueBlockOutRef,
    "--state-queue-block-out-ref",
  );
  const [threadUtxo, hubOracleUtxo, stateQueueBlockUtxo] = await Promise.all([
    fetchUtxoByOutRef({
      lucid,
      outRef: parsedThreadOutRef,
      label: `${label} step-01 computation-thread UTxO`,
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
      outRef: parsedStateQueueBlockOutRef,
      label: "state-queue block UTxO",
    }),
  ]);
  if (threadUtxo.address !== chain.steps[0].spendingScriptAddress) {
    throw new Error(
      `Thread UTxO ${outRefLabel(threadUtxo)} is not locked at ${label} step 01.`,
    );
  }
  const threadToken = requireComputationThreadToken({
    utxo: threadUtxo,
    computationThreadPolicyId,
    categoryId,
    categoryLabel: label,
  });
  requireInitialStepDatum({ threadUtxo, signer });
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
  // §2.5's anchor, read off the compact structure the block's
  // `transactions_root` committed — the only provenance `BodyAnchor` accepts.
  const verifiedTxId = txInclusion.nativeTxId;

  const chunks = publishedProofChunks ?? [];
  const funding = await fundStep(lucid, {
    signer,
    excluding: chunks.map(({ utxo }) => utxo),
  });
  const stepScriptCarriage = witnessSpendingValidatorCarriage({
    script: chain.steps[0].spendingScript,
    referenceUtxo: referenceScriptUtxo,
    label: `${label} step 01 validator`,
  });
  const inclusionCarriage = prepareNativeTxInclusionCarriage({
    blueprint,
    network,
    txInclusion,
    publishedProofChunks: chunks,
    witnessReferenceScripts,
    label: `${label} step 01`,
    baseReferenceInputs: [
      hubOracleUtxo,
      stateQueueBlockUtxo,
      ...stepScriptCarriage.referenceInputs,
    ],
  });
  const step02Datum = subject.step02Datum(signer.paymentKeyHash, verifiedTxId);
  const step02OutputMatches = computationThreadOutputPredicate({
    address: chain.steps[1].spendingScriptAddress,
    datum: step02Datum,
    unit: threadToken.unit,
  });
  let resolvedLayout: NoIdxStep01Layout | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, `${label} step 01`);
    const layout: NoIdxStep01Layout = {
      inputIndex: requireInputIndex(ctx, threadUtxo, `${label} step 01`),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        step02OutputMatches,
        `${label} step 01 output`,
      ),
      hubOracleRefInputIndex: requireReferenceInputIndex(
        ctx,
        hubOracleUtxo,
        `${label} step 01 hub oracle`,
      ),
      stateQueueNodeRefInputIndex: requireReferenceInputIndex(
        ctx,
        stateQueueBlockUtxo,
        `${label} step 01 state-queue node`,
      ),
    };
    resolvedLayout = layout;
    return subject.step01Redeemer(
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
      chain.steps[1].spendingScriptAddress,
      { kind: "inline", value: step02Datum },
      threadAssets,
    );
  const completedTx = inclusionCarriage.attachWithdrawal(
    stepScriptCarriage.attach(tx),
  );

  const signed = await completeStep(completedTx, funding);
  if (resolvedLayout === undefined) {
    throw new Error(
      `BuildTxWithRedeemer did not resolve ${label} step 01 layout.`,
    );
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: `V1 fraud-proof ${subject.scriptRole} step-01`,
        utxo: referenceScriptUtxo,
        expectedScript: chain.steps[0].spendingScript,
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
    firstStepAddress: chain.steps[0].spendingScriptAddress,
    secondStepAddress: chain.steps[1].spendingScriptAddress,
    badTxId: txInclusion.nativeTxId,
    verifiedTxId,
    inputIndex: Number(resolvedLayout.inputIndex),
    outputIndex: Number(resolvedLayout.outputIndex),
    hubOracleRefInputIndex: Number(resolvedLayout.hubOracleRefInputIndex),
    stateQueueNodeRefInputIndex: Number(
      resolvedLayout.stateQueueNodeRefInputIndex,
    ),
  };
};
