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
  daHashPreimageEvidenceFromCommittedLeaf,
  DaHashPreimageStep01SpendRedeemer,
  DaHashPreimageStep02Datum,
  selectDaHashPreimageStep01Route,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  credentialToAddress,
  Data,
  type LucidEvolution,
  type Network,
  type Script,
  scriptHashToCredential,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { type PublishedProofChunk } from "./proof-chunk-carriage.js";
import {
  encodeRawPhasMembershipProofRedeemer,
  fetchUtxoByOutRef,
  getCompiledScript,
  outRefLabel,
  parseOutRef,
  phasMembershipRewardAddress,
  requireSingletonUtxo,
  resolveDaHashPreimageDeploymentContracts,
  type ResolvedProverSigner,
  resolveFraudulentHeaderHash,
} from "./runtime.js";
import { completeStep, finishStep, fundStep } from "./step-completion.js";
import {
  PHAS_MEMBERSHIP_WITHDRAW_TITLE,
  requireComputationThreadToken,
  requireInitialStepDatum,
} from "./step-support.js";
import {
  buildDaHashPreimageStep01OversizedBlake2b,
  tryReadOversizedBlake2bState,
} from "./submit-da-hash-preimage-step-01.oversized-blake2b.js";
import { buildDaHashPreimageStep01OversizedChunks } from "./submit-da-hash-preimage-step-01.oversized-chunks.js";
import {
  type DaHashPreimageStep01Build,
  type DaHashPreimageStep01Layout,
  type SubmitDaHashPreimageTxInclusion,
} from "./submit-da-hash-preimage-step-01.parse-submit-da-hash-preimage-tx-inclusion.js";
import { computationThreadOutputPredicate } from "./tx-layout.js";
import {
  type FaultProofWitnessReferenceScripts,
  witnessSpendingValidatorCarriage,
  witnessWithdrawalValidatorCarriage,
} from "./witness-reference-scripts.js";

export const buildDaHashPreimageStep01 = async ({
  lucid,
  blueprint,
  deploymentInfo,
  network,
  signer,
  threadOutRef,
  stateQueueBlockOutRef,
  txInclusion,
  publishedLeafChunkUtxos,
  publishedProofChunks,
  blake2bBatchBytes,
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly blueprint: unknown;
  readonly deploymentInfo: unknown;
  readonly network: Network;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly stateQueueBlockOutRef: string;
  readonly txInclusion: SubmitDaHashPreimageTxInclusion;
  /** Published raw-bytes chunk UTxOs for Arm 1 (`593..60,000 B` leaves). */
  readonly publishedLeafChunkUtxos?: readonly UTxO[];
  /** Published MPF proof chunks for Arm 1 / Arm 2 delegated `mpf_chunked_verify`. */
  readonly publishedProofChunks?: readonly PublishedProofChunk[];
  /** Positive multiple-of-128 batch size for Arm 2 (`> 60,000 B` leaves). */
  readonly blake2bBatchBytes?: number;
  /** The mandatory published step-01 reference script. */
  readonly referenceScriptUtxo?: UTxO;
  /** Required published witness reference scripts for this transaction. */
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}): Promise<DaHashPreimageStep01Build> => {
  const resolvedDeployment = await resolveDaHashPreimageDeploymentContracts({
    blueprint,
    deploymentInfo,
    network,
    requireStateQueueMint: true,
  });
  const { daHashPreimageCategory, hubOraclePolicyId, contracts } =
    resolvedDeployment;
  const stateQueuePolicyId = resolvedDeployment.stateQueuePolicyId!;

  const parsedThreadOutRef = parseOutRef(threadOutRef, "--thread-out-ref");
  const parsedStateQueueBlockOutRef = parseOutRef(
    stateQueueBlockOutRef,
    "--state-queue-block-out-ref",
  );
  const [threadUtxo, hubOracleUtxo, stateQueueBlockUtxo] = await Promise.all([
    fetchUtxoByOutRef({
      lucid,
      outRef: parsedThreadOutRef,
      label: "da-hash-preimage step-01 computation-thread UTxO",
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
  if (
    threadUtxo.address !==
    contracts.daHashPreimage.steps[0].spendingScriptAddress
  ) {
    throw new Error(
      `Thread UTxO ${outRefLabel(threadUtxo)} is not locked at da-hash-preimage step 01.`,
    );
  }
  const threadToken = requireComputationThreadToken({
    utxo: threadUtxo,
    computationThreadPolicyId: contracts.computationThread.policyId,
    categoryId: daHashPreimageCategory.categoryId,
    categoryLabel: "da-hash-preimage",
  });
  const existingBlake2bState = tryReadOversizedBlake2bState({
    threadUtxo,
    signer,
  });
  if (existingBlake2bState === null) {
    requireInitialStepDatum({ threadUtxo, signer });
  }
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

  // Re-derive the counted commitment the L1 verifier will check, from the
  // on-chain header rather than from the prepared file.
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

  // Re-run the rule over the committed leaf bytes.
  const leafBytes = Buffer.from(txInclusion.committedLeafValueCbor, "hex");
  const evidence = daHashPreimageEvidenceFromCommittedLeaf({
    committedTxId: txInclusion.committedTxId,
    committedLeafValue: leafBytes,
  });
  if (!evidence.isViolation) {
    throw new Error(
      `--tx-inclusion committed leaf ${evidence.committedTxId} derives its own key; a valid block cannot be challenged.`,
    );
  }

  const stepScriptCarriage = witnessSpendingValidatorCarriage({
    script: contracts.daHashPreimage.steps[0].spendingScript,
    referenceUtxo: referenceScriptUtxo,
    label: "da-hash-preimage step 01 validator",
  });
  const route =
    existingBlake2bState !== null
      ? "oversizedBlake2b"
      : selectDaHashPreimageStep01Route(leafBytes.length);
  if (route === "oversizedChunks") {
    return await buildDaHashPreimageStep01OversizedChunks({
      lucid,
      blueprint,
      network,
      signer,
      threadOutRef,
      stateQueueBlockOutRef,
      threadUtxo,
      threadToken,
      hubOracleUtxo,
      stateQueueBlockUtxo,
      computationThreadPolicyId: contracts.computationThread.policyId,
      firstStepAddress: contracts.daHashPreimage.steps[0].spendingScriptAddress,
      secondStepAddress:
        contracts.daHashPreimage.steps[1].spendingScriptAddress,
      step01Script: contracts.daHashPreimage.steps[0].spendingScript,
      stepScriptCarriage,
      referenceScriptUtxo,
      witnessReferenceScripts,
      txInclusion,
      evidence,
      leafBytes,
      publishedLeafChunkUtxos,
      publishedProofChunks,
    });
  }
  if (route === "oversizedBlake2b") {
    return await buildDaHashPreimageStep01OversizedBlake2b({
      lucid,
      blueprint,
      network,
      signer,
      threadOutRef,
      stateQueueBlockOutRef,
      threadUtxo,
      threadToken,
      hubOracleUtxo,
      stateQueueBlockUtxo,
      computationThreadPolicyId: contracts.computationThread.policyId,
      firstStepAddress: contracts.daHashPreimage.steps[0].spendingScriptAddress,
      secondStepAddress:
        contracts.daHashPreimage.steps[1].spendingScriptAddress,
      step01Script: contracts.daHashPreimage.steps[0].spendingScript,
      stepScriptCarriage,
      referenceScriptUtxo,
      witnessReferenceScripts,
      txInclusion,
      evidence,
      leafBytes,
      publishedProofChunks,
      existingState: existingBlake2bState,
      blake2bBatchBytes,
    });
  }

  const funding = await fundStep(lucid, { signer });
  const phasMembershipScript: Script = {
    type: "PlutusV3",
    script: getCompiledScript(blueprint, PHAS_MEMBERSHIP_WITHDRAW_TITLE),
  };
  const phasRewardAddress = phasMembershipRewardAddress(
    network,
    phasMembershipScript,
  );
  const phasMembershipCarriage = witnessWithdrawalValidatorCarriage({
    script: phasMembershipScript,
    referenceUtxo: witnessReferenceScripts?.phasMembershipWithdraw,
    label: "da-hash-preimage step 01 PHAS membership",
  });
  const referenceInputs = [
    hubOracleUtxo,
    stateQueueBlockUtxo,
    ...stepScriptCarriage.referenceInputs,
    ...phasMembershipCarriage.referenceInputs,
  ];
  const step02Datum = Data.to(
    {
      fraud_prover: signer.paymentKeyHash,
      data: {
        verdict: evidence.verdict,
      },
    },
    DaHashPreimageStep02Datum,
  );
  const step02OutputMatches = computationThreadOutputPredicate({
    address: contracts.daHashPreimage.steps[1].spendingScriptAddress,
    datum: step02Datum,
    unit: threadToken.unit,
  });
  let resolvedLayout: DaHashPreimageStep01Layout | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, "da-hash-preimage step 01");
    const layout: DaHashPreimageStep01Layout = {
      inputIndex: requireInputIndex(
        ctx,
        threadUtxo,
        "da-hash-preimage step 01",
      ),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        step02OutputMatches,
        "da-hash-preimage step 01 output",
      ),
      hubOracleRefInputIndex: requireReferenceInputIndex(
        ctx,
        hubOracleUtxo,
        "da-hash-preimage step 01 hub oracle",
      ),
      stateQueueNodeRefInputIndex: requireReferenceInputIndex(
        ctx,
        stateQueueBlockUtxo,
        "da-hash-preimage step 01 state-queue node",
      ),
    };
    resolvedLayout = layout;
    return Data.to(
      {
        Continue: [
          {
            NativeTxInclusionArgs: {
              input_index: layout.inputIndex,
              output_index: layout.outputIndex,
              hub_ref_input_index: layout.hubOracleRefInputIndex,
              state_queue_node_ref_input_index:
                layout.stateQueueNodeRefInputIndex,
              native_tx_id: txInclusion.committedTxId,
              l2_transaction_source_cbor: txInclusion.committedLeafValueCbor,
              transactions_phas_root: txInclusion.transactionsPhasRoot,
              tx_membership_proof: txInclusion.txMembershipProof,
            },
          },
        ],
      },
      DaHashPreimageStep01SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const threadAssets = {
    lovelace: threadUtxo.assets.lovelace ?? 0n,
    [threadToken.unit]: 1n,
  };

  const tx = funding.tx
    .collectFrom([threadUtxo], redeemer)
    .readFrom(referenceInputs)
    .withdraw(
      phasRewardAddress,
      0n,
      encodeRawPhasMembershipProofRedeemer({
        root: txInclusion.transactionsPhasRoot,
        keyBytes: txInclusion.committedTxId,
        valueBytes: txInclusion.committedLeafValueCbor,
        membershipProofCbor: txInclusion.txMembershipProofCbor,
      }),
    )
    .pay.ToContract(
      contracts.daHashPreimage.steps[1].spendingScriptAddress,
      {
        kind: "inline",
        value: step02Datum,
      },
      threadAssets,
    );
  const completedTx = phasMembershipCarriage.attach(
    stepScriptCarriage.attach(tx),
  );

  const signed = await completeStep(completedTx, funding);
  if (resolvedLayout === undefined) {
    throw new Error(
      "BuildTxWithRedeemer did not resolve da-hash-preimage step 01 layout.",
    );
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof da-hash-preimage step-01",
        utxo: referenceScriptUtxo,
        expectedScript: contracts.daHashPreimage.steps[0].spendingScript,
      },
      {
        role: "membership proof withdrawal",
        utxo: witnessReferenceScripts?.phasMembershipWithdraw,
        expectedScript: phasMembershipScript,
      },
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
    firstStepAddress: contracts.daHashPreimage.steps[0].spendingScriptAddress,
    secondStepAddress: contracts.daHashPreimage.steps[1].spendingScriptAddress,
    committedTxId: evidence.committedTxId,
    verdict: evidence.verdict,
    embeddedTxId: evidence.embeddedTxId,
    derivedTxId: evidence.derivedTxId,
    committedLeafByteCount: txInclusion.committedLeafValueCbor.length / 2,
    inputIndex: Number(resolvedLayout.inputIndex),
    outputIndex: Number(resolvedLayout.outputIndex),
    hubOracleRefInputIndex: Number(resolvedLayout.hubOracleRefInputIndex),
    stateQueueNodeRefInputIndex: Number(
      resolvedLayout.stateQueueNodeRefInputIndex,
    ),
    arm: "inline",
    completedStep01: true,
  };
};
