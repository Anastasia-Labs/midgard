import { computeHash32 } from "@al-ft/midgard-core";
import {
  commitCountedRootProgram,
  getHeaderFromStateQueueDatum,
  getLinkedListNodeViewFromUTxO,
  HUB_ORACLE_ASSET_NAME,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireReferenceInputIndex,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  adjudicateCountedRootLeaf,
  DaHashPreimageStep01CountedRootBlake2bStartSpendRedeemer,
  DaHashPreimageStep01CountedRootBlake2bStepSpendRedeemer,
  DaHashPreimageStep01CountedRootChunksSpendRedeemer,
  DaHashPreimageStep01CountedRootInlineDataSpendRedeemer,
  DaHashPreimageStep01OversizedBlake2bDatum,
  type DaHashPreimageStep01OversizedBlake2bState,
  DaHashPreimageStep02Datum,
  initialBlake2b256ChainingValue,
  isValidCountedRootLeafData,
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

import { type PublishedProofChunk } from "../proof-chunk-carriage.js";
import {
  fetchUtxoByOutRef,
  outRefLabel,
  parseOutRef,
  requireSingletonUtxo,
  resolveDaHashPreimageDeploymentContracts,
  type ResolvedProverSigner,
  resolveFraudulentHeaderHash,
} from "../runtime.js";
import { completeStep, finishStep, fundStep } from "../step-completion.js";
import {
  requireComputationThreadToken,
  requireInitialStepDatum,
} from "../step-support.js";
import { tryReadOversizedBlake2bState } from "../submit-da-hash-preimage-step-01.oversized-blake2b.js";
import { requirePublishedLeafChunks } from "../submit-da-hash-preimage-step-01.oversized-chunks.js";
import { type DaHashPreimageStep01Layout } from "../submit-da-hash-preimage-step-01.parse-submit-da-hash-preimage-tx-inclusion.js";
import { computationThreadOutputPredicate, uniqueUtxos } from "../tx-layout.js";
import {
  type FaultProofWitnessReferenceScripts,
  witnessSpendingValidatorCarriage,
} from "../witness-reference-scripts.js";
import {
  type DaHashPreimageCountedRootSubArm,
  type DaHashPreimageStep01CountedRootBuild,
  headerCommitmentForDomain,
  planDaHashPreimageCountedRootBlake2bBatch,
  prepareCountedRootMembership,
  type SubmitDaHashPreimageCountedRootInclusion,
} from "./counted-root-helpers.js";

export {
  type DaHashPreimageCountedRootSubArm,
  type DaHashPreimageStep01CountedRootBuild,
  planDaHashPreimageCountedRootBlake2bBatch,
  type SubmitDaHashPreimageCountedRootInclusion,
};

/**
 * Builds `da_hash_preimage/step_01` Arm 3 (`MalformedCountedRootLeaf`) for
 * `subArm 0` (chunks), `subArm 1` (streaming Blake2b-256 Start/Step), or
 * `subArm 2` (ref-input inline Data leaf).
 */
export const buildDaHashPreimageStep01CountedRootLeaf = async ({
  lucid,
  blueprint,
  deploymentInfo,
  network,
  signer,
  threadOutRef,
  stateQueueBlockOutRef,
  inclusion,
  subArm,
  publishedLeafChunkUtxos,
  leafDataRefUtxo,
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
  readonly inclusion: SubmitDaHashPreimageCountedRootInclusion;
  readonly subArm?: DaHashPreimageCountedRootSubArm;
  readonly publishedLeafChunkUtxos?: readonly UTxO[];
  readonly leafDataRefUtxo?: UTxO;
  readonly publishedProofChunks?: readonly PublishedProofChunk[];
  readonly blake2bBatchBytes?: number;
  readonly referenceScriptUtxo?: UTxO;
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}): Promise<DaHashPreimageStep01CountedRootBuild> => {
  const resolvedDeployment = await resolveDaHashPreimageDeploymentContracts({
    blueprint,
    deploymentInfo,
    network,
    requireStateQueueMint: true,
  });
  const { daHashPreimageCategory, hubOraclePolicyId, contracts } =
    resolvedDeployment;
  const stateQueuePolicyId = resolvedDeployment.stateQueuePolicyId!;
  const [threadUtxo, hubOracleUtxo, stateQueueBlockUtxo] = await Promise.all([
    fetchUtxoByOutRef({
      lucid,
      outRef: parseOutRef(threadOutRef, "--thread-out-ref"),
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
      outRef: parseOutRef(stateQueueBlockOutRef, "--state-queue-block-out-ref"),
      label: "state-queue block UTxO",
    }),
  ]);
  const firstStepAddress =
    contracts.daHashPreimage.steps[0].spendingScriptAddress;
  const secondStepAddress =
    contracts.daHashPreimage.steps[1].spendingScriptAddress;
  if (threadUtxo.address !== firstStepAddress) {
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
  const existingState = tryReadOversizedBlake2bState({ threadUtxo, signer });
  if (existingState === null) requireInitialStepDatum({ threadUtxo, signer });
  const headerHash = resolveFraudulentHeaderHash({
    stateQueuePolicyId,
    fraudulentBlockUtxo: stateQueueBlockUtxo,
  });
  if (headerHash !== threadToken.fraudulentHeaderHash) {
    throw new Error(
      `State-queue header hash ${headerHash} differs from thread header hash ${threadToken.fraudulentHeaderHash}.`,
    );
  }
  const nodeView = await Effect.runPromise(
    getLinkedListNodeViewFromUTxO(stateQueueBlockUtxo),
  );
  const header = await Effect.runPromise(
    getHeaderFromStateQueueDatum(nodeView),
  );
  const target = headerCommitmentForDomain(header, inclusion.domainTag);
  const derivedCountedRoot = await Effect.runPromise(
    commitCountedRootProgram({
      domain: target.domain,
      phasRoot: inclusion.phasRoot,
      count: target.count,
    }),
  );
  if (derivedCountedRoot !== target.root) {
    throw new Error(
      `da-hash-preimage Arm 3 phasRoot does not open header root for domainTag ${String(inclusion.domainTag)}.`,
    );
  }
  const leafBytes = Buffer.from(inclusion.leafValueCborHex, "hex");
  const adjudication = adjudicateCountedRootLeaf({
    domainTag: inclusion.domainTag,
    leafBytes,
  });
  if (!adjudication.isViolation || adjudication.reason === null) {
    throw new Error(
      `da-hash-preimage Arm 3 leaf is valid for domainTag ${String(inclusion.domainTag)}.`,
    );
  }
  const chosenSubArm: DaHashPreimageCountedRootSubArm =
    existingState !== null
      ? "blake2b"
      : (subArm ??
        (leafDataRefUtxo !== undefined
          ? "inlineData"
          : publishedLeafChunkUtxos !== undefined &&
              publishedLeafChunkUtxos.length > 0
            ? "chunks"
            : "blake2b"));
  const valueHash = computeHash32(leafBytes).toString("hex");
  const stepScriptCarriage = witnessSpendingValidatorCarriage({
    script: contracts.daHashPreimage.steps[0].spendingScript,
    referenceUtxo: referenceScriptUtxo,
    label: "da-hash-preimage step 01 validator",
  });
  const isStart = existingState === null;
  const membership = isStart
    ? prepareCountedRootMembership({
        blueprint,
        network,
        inclusion,
        publishedProofChunks,
        witnessReferenceScripts,
        label: `da-hash-preimage Arm 3 ${chosenSubArm}`,
      })
    : null;

  let nextAddress = secondStepAddress;
  let nextDatum = Data.to(
    {
      fraud_prover: signer.paymentKeyHash,
      data: { verdict: "MalformedSource" },
    },
    DaHashPreimageStep02Datum,
  );
  let completedStep01 = true;
  let nextBlake2bState: DaHashPreimageStep01OversizedBlake2bState | undefined;
  let extraRefs: readonly UTxO[] = [];
  let batchHex = "";

  if (chosenSubArm === "chunks") {
    extraRefs = requirePublishedLeafChunks({
      leafBytes,
      publishedLeafChunkUtxos,
    });
  } else if (chosenSubArm === "inlineData") {
    if (leafDataRefUtxo?.datum == null) {
      throw new Error(
        "da-hash-preimage Arm 3 subArm 2 requires leafDataRefUtxo with inline datum.",
      );
    }
    const decoded = Data.from(leafDataRefUtxo.datum);
    if (
      computeHash32(Buffer.from(Data.to(decoded), "hex")).toString("hex") !==
        valueHash ||
      isValidCountedRootLeafData(inclusion.domainTag, decoded)
    ) {
      throw new Error(
        "da-hash-preimage Arm 3 subArm 2 leafDataRefUtxo does not match malformed leaf.",
      );
    }
    extraRefs = [leafDataRefUtxo];
  } else {
    if (
      existingState !== null &&
      (existingState.value_hash !== valueHash ||
        existingState.total_length !== BigInt(leafBytes.length))
    ) {
      throw new Error(
        "da-hash-preimage Arm 3 subArm 1 state does not match committed leaf.",
      );
    }
    const hop = planDaHashPreimageCountedRootBlake2bBatch({
      domainTag: inclusion.domainTag,
      leafBytes,
      chainingValue: isStart
        ? initialBlake2b256ChainingValue()
        : Buffer.from(existingState.chaining_value, "hex"),
      cursor: isStart ? 0 : Number(existingState.cursor),
      batchBytes: blake2bBatchBytes,
    });
    if (hop.isFinal && hop.digest?.toString("hex") !== valueHash) {
      throw new Error(
        "da-hash-preimage Arm 3 subArm 1 final Blake2b-256 digest mismatch.",
      );
    }
    batchHex = hop.batch.toString("hex");
    completedStep01 = hop.isFinal;
    if (!hop.isFinal) {
      nextBlake2bState = {
        value_hash: valueHash,
        chaining_value: hop.nextChainingValue.toString("hex"),
        cursor: BigInt(hop.nextCursor),
        total_length: BigInt(leafBytes.length),
      };
      nextAddress = firstStepAddress;
      nextDatum = Data.to(
        { fraud_prover: signer.paymentKeyHash, data: nextBlake2bState },
        DaHashPreimageStep01OversizedBlake2bDatum,
      );
    }
  }

  const nextOutputMatches = computationThreadOutputPredicate({
    address: nextAddress,
    datum: nextDatum,
    unit: threadToken.unit,
  });
  const funding = await fundStep(lucid, {
    signer,
    excluding: [
      ...extraRefs,
      ...(publishedProofChunks?.map(({ utxo }) => utxo) ?? []),
    ],
  });
  const referenceInputs = uniqueUtxos([
    ...(isStart ? [hubOracleUtxo, stateQueueBlockUtxo] : []),
    ...extraRefs,
    ...stepScriptCarriage.referenceInputs,
    ...(membership?.referenceInputs ?? []),
  ]);
  let resolvedLayout: DaHashPreimageStep01Layout | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, "da-hash-preimage Arm 3");
    const inputIndex = requireInputIndex(
      ctx,
      threadUtxo,
      "da-hash-preimage Arm 3",
    );
    const outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      nextOutputMatches,
      "da-hash-preimage Arm 3 output",
    );
    if (chosenSubArm === "blake2b" && !isStart) {
      resolvedLayout = {
        inputIndex,
        outputIndex,
        hubOracleRefInputIndex: -1n,
        stateQueueNodeRefInputIndex: -1n,
      };
      return Data.to(
        {
          Continue: [
            {
              input_index: inputIndex,
              output_index: outputIndex,
              sub_arm: 1n,
              batch_bytes: batchHex,
            },
          ],
        },
        DaHashPreimageStep01CountedRootBlake2bStepSpendRedeemer,
      );
    }
    const hubIdx = requireReferenceInputIndex(
      ctx,
      hubOracleUtxo,
      "da-hash-preimage Arm 3 hub oracle",
    );
    const nodeIdx = requireReferenceInputIndex(
      ctx,
      stateQueueBlockUtxo,
      "da-hash-preimage Arm 3 state-queue node",
    );
    resolvedLayout = {
      inputIndex,
      outputIndex,
      hubOracleRefInputIndex: hubIdx,
      stateQueueNodeRefInputIndex: nodeIdx,
    };
    const commonArgs = {
      input_index: inputIndex,
      output_index: outputIndex,
      domain_tag: BigInt(inclusion.domainTag),
      hub_ref_input_index: hubIdx,
      state_queue_node_ref_input_index: nodeIdx,
      key: inclusion.keyCborHex,
      value_hash: valueHash,
      phas_root: inclusion.phasRoot,
      membership_by_hash: membership!.carriage(ctx),
    };
    if (chosenSubArm === "chunks") {
      return Data.to(
        {
          Continue: [
            {
              ...commonArgs,
              sub_arm: 0n,
              chunk_ref_indices: extraRefs.map((utxo) =>
                requireReferenceInputIndex(
                  ctx,
                  utxo,
                  "da-hash-preimage Arm 3 leaf chunk",
                ),
              ),
            },
          ],
        },
        DaHashPreimageStep01CountedRootChunksSpendRedeemer,
      );
    }
    if (chosenSubArm === "inlineData") {
      return Data.to(
        {
          Continue: [
            {
              ...commonArgs,
              sub_arm: 2n,
              data_ref_input_index: requireReferenceInputIndex(
                ctx,
                extraRefs[0]!,
                "da-hash-preimage Arm 3 inline data leaf",
              ),
            },
          ],
        },
        DaHashPreimageStep01CountedRootInlineDataSpendRedeemer,
      );
    }
    return Data.to(
      {
        Continue: [
          {
            ...commonArgs,
            sub_arm: 1n,
            total_length: BigInt(leafBytes.length),
            batch_bytes: batchHex,
          },
        ],
      },
      DaHashPreimageStep01CountedRootBlake2bStartSpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;

  const baseTx = funding.tx
    .collectFrom([threadUtxo], redeemer)
    .readFrom([...referenceInputs])
    .pay.ToContract(
      nextAddress,
      { kind: "inline", value: nextDatum },
      {
        lovelace: threadUtxo.assets.lovelace ?? 0n,
        [threadToken.unit]: 1n,
      },
    );
  const completedTx = stepScriptCarriage.attach(
    membership !== null ? membership.attachWithdrawal(baseTx) : baseTx,
  );
  const signed = await completeStep(completedTx, funding);
  if (resolvedLayout === undefined) {
    throw new Error(
      "BuildTxWithRedeemer did not resolve da-hash-preimage Arm 3 layout.",
    );
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof da-hash-preimage step-01",
        utxo: referenceScriptUtxo,
        expectedScript: contracts.daHashPreimage.steps[0].spendingScript,
      },
      ...(membership?.referenceScriptCandidates ?? []),
    ],
  });
  return {
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${resolvedLayout.outputIndex.toString()}`,
    domainTag: inclusion.domainTag,
    subArm: chosenSubArm,
    reason: adjudication.reason,
    completedStep01,
    ...(nextBlake2bState === undefined
      ? {}
      : { oversizedBlake2bState: nextBlake2bState }),
  };
};
