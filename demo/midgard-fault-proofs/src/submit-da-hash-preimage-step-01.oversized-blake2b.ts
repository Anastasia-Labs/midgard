import {
  computeHash32,
  MIDGARD_BLAKE2B_256_BLOCK_BYTES,
} from "@al-ft/midgard-core";
import {
  requireInputIndex,
  requireOwnSpendPurpose,
  requireReferenceInputIndex,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  compressBlake2b256Blocks,
  DA_HASH_PREIMAGE_BLAKE2B_DEFAULT_BATCH_BYTES,
  DA_HASH_PREIMAGE_MAX_VALID_SOURCE_LEAF_BYTES,
  DaHashPreimageStep01OversizedBlake2bDatum,
  type DaHashPreimageStep01OversizedBlake2bState,
  DaHashPreimageStep01OversizedBlake2bStepSpendRedeemer,
  DaHashPreimageStep01SpendRedeemer,
  DaHashPreimageStep02Datum,
  initialBlake2b256ChainingValue,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type UTxO,
} from "@lucid-evolution/lucid";

import type { ResolvedProverSigner } from "./runtime.js";
import { completeStep, finishStep, fundStep } from "./step-completion.js";
import {
  type OversizedStep01Common,
  prepareMembershipByHash,
} from "./submit-da-hash-preimage-step-01.oversized-chunks.js";
import {
  type DaHashPreimageStep01Build,
  type DaHashPreimageStep01Layout,
} from "./submit-da-hash-preimage-step-01.parse-submit-da-hash-preimage-tx-inclusion.js";
import { computationThreadOutputPredicate, uniqueUtxos } from "./tx-layout.js";

/** Plans one Arm 2 Blake2b-256 hop over `leafBytes` from `cursor`. */
export const planDaHashPreimageBlake2bBatch = ({
  leafBytes,
  chainingValue,
  cursor,
  batchBytes = DA_HASH_PREIMAGE_BLAKE2B_DEFAULT_BATCH_BYTES,
}: {
  readonly leafBytes: Uint8Array;
  readonly chainingValue: Uint8Array;
  readonly cursor: number;
  readonly batchBytes?: number;
}): Readonly<{
  batch: Buffer;
  nextChainingValue: Buffer;
  nextCursor: number;
  isFinal: boolean;
  digest: Buffer | null;
}> => {
  if (
    !Number.isSafeInteger(batchBytes) ||
    batchBytes <= 0 ||
    batchBytes % MIDGARD_BLAKE2B_256_BLOCK_BYTES !== 0
  ) {
    throw new Error(
      `da-hash-preimage Arm 2 blake2bBatchBytes must be a positive multiple of ${String(MIDGARD_BLAKE2B_256_BLOCK_BYTES)}.`,
    );
  }
  if (leafBytes.length <= DA_HASH_PREIMAGE_MAX_VALID_SOURCE_LEAF_BYTES) {
    throw new Error(
      "da-hash-preimage Arm 2 requires a leaf strictly larger than 592 bytes.",
    );
  }
  const remaining = leafBytes.length - cursor;
  const take = remaining <= batchBytes ? remaining : batchBytes;
  const batch = Buffer.from(leafBytes.subarray(cursor, cursor + take));
  const compressed = compressBlake2b256Blocks({
    chainingValue,
    cursor,
    totalLength: leafBytes.length,
    batchBytes: batch,
  });
  return Object.freeze({
    batch,
    nextChainingValue: compressed.chainingValue,
    nextCursor: compressed.cursor,
    isFinal: compressed.cursor === leafBytes.length,
    digest: compressed.digest,
  });
};

/** Decodes an in-flight Arm 2 `OversizedBlake2bState` when the thread datum carries `Some(Constr 1 [..])`. */
export const tryReadOversizedBlake2bState = ({
  threadUtxo,
  signer,
}: {
  readonly threadUtxo: UTxO;
  readonly signer: ResolvedProverSigner;
}): DaHashPreimageStep01OversizedBlake2bState | null => {
  if (threadUtxo.datum == null) return null;
  try {
    const datum = Data.from(
      threadUtxo.datum,
      DaHashPreimageStep01OversizedBlake2bDatum,
    );
    if (datum.data === null) return null;
    if (datum.fraud_prover !== signer.paymentKeyHash) {
      throw new Error(
        `Thread UTxO fraud_prover ${datum.fraud_prover} does not match prover signer ${signer.paymentKeyHash}.`,
      );
    }
    return datum.data;
  } catch (error) {
    if (
      error instanceof Error &&
      error.message.includes("does not match prover signer")
    ) {
      throw error;
    }
    return null;
  }
};

/** Builds Arm 2 (`OversizedLeafBlake2b`) Start or Step/Finish hop for `> 60,000 B` leaves. */
export const buildDaHashPreimageStep01OversizedBlake2b = async (
  common: OversizedStep01Common & {
    readonly existingState: DaHashPreimageStep01OversizedBlake2bState | null;
    readonly blake2bBatchBytes: number | undefined;
  },
): Promise<DaHashPreimageStep01Build> => {
  const valueHash = computeHash32(common.leafBytes).toString("hex");
  const isStart = common.existingState === null;
  if (common.existingState !== null) {
    if (common.existingState.value_hash !== valueHash) {
      throw new Error(
        "da-hash-preimage step 01 Arm 2 state value_hash does not match committed leaf.",
      );
    }
    if (common.existingState.total_length !== BigInt(common.leafBytes.length)) {
      throw new Error(
        "da-hash-preimage step 01 Arm 2 state total_length does not match committed leaf.",
      );
    }
  }
  const hop = planDaHashPreimageBlake2bBatch({
    leafBytes: common.leafBytes,
    chainingValue: isStart
      ? initialBlake2b256ChainingValue()
      : Buffer.from(common.existingState.chaining_value, "hex"),
    cursor: isStart ? 0 : Number(common.existingState.cursor),
    batchBytes: common.blake2bBatchBytes,
  });
  if (hop.isFinal && hop.digest?.toString("hex") !== valueHash) {
    throw new Error(
      "da-hash-preimage step 01 Arm 2 final Blake2b-256 digest mismatch.",
    );
  }
  const membership = isStart
    ? prepareMembershipByHash({
        blueprint: common.blueprint,
        network: common.network,
        txInclusion: common.txInclusion,
        publishedProofChunks: common.publishedProofChunks,
        witnessReferenceScripts: common.witnessReferenceScripts,
        label: "da-hash-preimage step 01 Arm 2",
      })
    : null;
  const nextState: DaHashPreimageStep01OversizedBlake2bState | undefined =
    hop.isFinal
      ? undefined
      : {
          value_hash: valueHash,
          chaining_value: hop.nextChainingValue.toString("hex"),
          cursor: BigInt(hop.nextCursor),
          total_length: BigInt(common.leafBytes.length),
        };
  const nextAddress = hop.isFinal
    ? common.secondStepAddress
    : common.firstStepAddress;
  const nextDatum = hop.isFinal
    ? Data.to(
        {
          fraud_prover: common.signer.paymentKeyHash,
          data: { verdict: "MalformedSource" },
        },
        DaHashPreimageStep02Datum,
      )
    : Data.to(
        { fraud_prover: common.signer.paymentKeyHash, data: nextState! },
        DaHashPreimageStep01OversizedBlake2bDatum,
      );
  const nextOutputMatches = computationThreadOutputPredicate({
    address: nextAddress,
    datum: nextDatum,
    unit: common.threadToken.unit,
  });
  const funding = await fundStep(common.lucid, { signer: common.signer });
  const referenceInputs = uniqueUtxos([
    ...(isStart ? [common.hubOracleUtxo, common.stateQueueBlockUtxo] : []),
    ...common.stepScriptCarriage.referenceInputs,
    ...(membership?.referenceInputs ?? []),
  ]);
  let resolvedLayout: DaHashPreimageStep01Layout | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, common.threadUtxo, "da-hash-preimage step 01");
    const inputIndex = requireInputIndex(
      ctx,
      common.threadUtxo,
      "da-hash-preimage step 01",
    );
    const outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      nextOutputMatches,
      "da-hash-preimage step 01 output",
    );
    if (!isStart) {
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
              batch_bytes: hop.batch.toString("hex"),
            },
          ],
        },
        DaHashPreimageStep01OversizedBlake2bStepSpendRedeemer,
      );
    }
    const layout: DaHashPreimageStep01Layout = {
      inputIndex,
      outputIndex,
      hubOracleRefInputIndex: requireReferenceInputIndex(
        ctx,
        common.hubOracleUtxo,
        "da-hash-preimage step 01 hub oracle",
      ),
      stateQueueNodeRefInputIndex: requireReferenceInputIndex(
        ctx,
        common.stateQueueBlockUtxo,
        "da-hash-preimage step 01 state-queue node",
      ),
    };
    resolvedLayout = layout;
    return Data.to(
      {
        Continue: [
          {
            OversizedLeafBlake2b: {
              input_index: layout.inputIndex,
              output_index: layout.outputIndex,
              hub_ref_input_index: layout.hubOracleRefInputIndex,
              state_queue_node_ref_input_index:
                layout.stateQueueNodeRefInputIndex,
              native_tx_id: common.txInclusion.committedTxId,
              value_hash: valueHash,
              transactions_phas_root: common.txInclusion.transactionsPhasRoot,
              membership_by_hash: membership!.carriage(ctx),
              total_length: BigInt(common.leafBytes.length),
              batch_bytes: hop.batch.toString("hex"),
            },
          },
        ],
      },
      DaHashPreimageStep01SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const threadAssets = {
    lovelace: common.threadUtxo.assets.lovelace ?? 0n,
    [common.threadToken.unit]: 1n,
  };
  const baseTx = funding.tx
    .collectFrom([common.threadUtxo], redeemer)
    .readFrom([...referenceInputs])
    .pay.ToContract(
      nextAddress,
      { kind: "inline", value: nextDatum },
      threadAssets,
    );
  const completedTx = common.stepScriptCarriage.attach(
    membership !== null ? membership.attachWithdrawal(baseTx) : baseTx,
  );
  const signed = await completeStep(completedTx, funding);
  if (resolvedLayout === undefined) {
    throw new Error(
      "BuildTxWithRedeemer did not resolve da-hash-preimage step 01 Arm 2 layout.",
    );
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof da-hash-preimage step-01",
        utxo: common.referenceScriptUtxo,
        expectedScript: common.step01Script,
      },
      ...(membership?.referenceScriptCandidates ?? []),
    ],
  });
  return {
    transaction,
    walletSource: common.signer.source,
    proverAddress: common.signer.address,
    fraudProver: common.signer.paymentKeyHash,
    threadOutRef: common.threadOutRef,
    nextThreadOutRef: `${transaction.txHash}#${resolvedLayout.outputIndex.toString()}`,
    stateQueueBlockOutRef: common.stateQueueBlockOutRef,
    fraudulentHeaderHash: common.threadToken.fraudulentHeaderHash,
    computationThreadPolicyId: common.computationThreadPolicyId,
    computationThreadAssetName: common.threadToken.assetName,
    computationThreadUnit: common.threadToken.unit,
    firstStepAddress: common.firstStepAddress,
    secondStepAddress: common.secondStepAddress,
    committedTxId: common.evidence.committedTxId,
    verdict: common.evidence.verdict,
    embeddedTxId: common.evidence.embeddedTxId,
    derivedTxId: common.evidence.derivedTxId,
    committedLeafByteCount: common.leafBytes.length,
    inputIndex: Number(resolvedLayout.inputIndex),
    outputIndex: Number(resolvedLayout.outputIndex),
    hubOracleRefInputIndex: Number(resolvedLayout.hubOracleRefInputIndex),
    stateQueueNodeRefInputIndex: Number(
      resolvedLayout.stateQueueNodeRefInputIndex,
    ),
    arm: "oversizedBlake2b",
    completedStep01: hop.isFinal,
    ...(nextState === undefined ? {} : { oversizedBlake2bState: nextState }),
  };
};
