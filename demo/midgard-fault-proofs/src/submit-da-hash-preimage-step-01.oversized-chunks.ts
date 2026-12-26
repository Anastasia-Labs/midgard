import { computeHash32, MIDGARD_CHUNK_BYTES_K } from "@al-ft/midgard-core";
import {
  type MembershipCarriage,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireReferenceInputIndex,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  type DaHashPreimageEvidence,
  DaHashPreimageStep01SpendRedeemer,
  DaHashPreimageStep02Datum,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type Network,
  type Script,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  builtChunkReferenceIndices,
  chunkedMembershipClaimRedeemer,
  chunkedVerifyWithdrawalScript,
  type PublishedProofChunk,
} from "./proof-chunk-carriage.js";
import {
  outRefLabel,
  phasMembershipRewardAddress,
  type ResolvedProverSigner,
} from "./runtime.js";
import { completeStep, finishStep, fundStep } from "./step-completion.js";
import {
  type DaHashPreimageStep01Build,
  type DaHashPreimageStep01Layout,
  type SubmitDaHashPreimageTxInclusion,
} from "./submit-da-hash-preimage-step-01.parse-submit-da-hash-preimage-tx-inclusion.js";
import { computationThreadOutputPredicate, uniqueUtxos } from "./tx-layout.js";
import {
  type FaultProofWitnessReferenceScripts,
  type WitnessScriptCarriage,
  witnessWithdrawalValidatorCarriage,
} from "./witness-reference-scripts.js";

export type OversizedStep01Common = {
  readonly lucid: LucidEvolution;
  readonly blueprint: unknown;
  readonly network: Network;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly stateQueueBlockOutRef: string;
  readonly threadUtxo: UTxO;
  readonly threadToken: {
    readonly unit: string;
    readonly assetName: string;
    readonly fraudulentHeaderHash: string;
  };
  readonly hubOracleUtxo: UTxO;
  readonly stateQueueBlockUtxo: UTxO;
  readonly computationThreadPolicyId: string;
  readonly firstStepAddress: string;
  readonly secondStepAddress: string;
  readonly step01Script: Script;
  readonly stepScriptCarriage: WitnessScriptCarriage;
  readonly referenceScriptUtxo: UTxO | undefined;
  readonly witnessReferenceScripts:
    | FaultProofWitnessReferenceScripts
    | undefined;
  readonly txInclusion: SubmitDaHashPreimageTxInclusion;
  readonly evidence: DaHashPreimageEvidence;
  readonly leafBytes: Buffer;
  readonly publishedProofChunks: readonly PublishedProofChunk[] | undefined;
};

/** Splits an oversized committed leaf into raw chunks of at most 15,148 bytes for Arm 1. */
export const splitDaHashPreimageLeafChunks = (
  leafBytes: Uint8Array,
): readonly Buffer[] => {
  if (leafBytes.length === 0) {
    throw new Error("da-hash-preimage Arm 1 leaf must be non-empty.");
  }
  const chunks: Buffer[] = [];
  for (
    let offset = 0;
    offset < leafBytes.length;
    offset += MIDGARD_CHUNK_BYTES_K
  ) {
    chunks.push(
      Buffer.from(
        leafBytes.subarray(
          offset,
          Math.min(leafBytes.length, offset + MIDGARD_CHUNK_BYTES_K),
        ),
      ),
    );
  }
  return Object.freeze(chunks);
};

/** Encodes one raw byte chunk as the inline Plutus Data `B chunk` read by `pconcatRawChunks`. */
export const encodeDaHashPreimageLeafChunkDatum = (chunk: Uint8Array): string =>
  Data.to(Buffer.from(chunk).toString("hex"));

/** Verifies published raw chunk UTxOs decode as `Data.Bytes()` and reconstruct `leafBytes`. */
export const requirePublishedLeafChunks = ({
  leafBytes,
  publishedLeafChunkUtxos,
}: {
  readonly leafBytes: Uint8Array;
  readonly publishedLeafChunkUtxos: readonly UTxO[] | undefined;
}): readonly UTxO[] => {
  if (
    publishedLeafChunkUtxos === undefined ||
    publishedLeafChunkUtxos.length === 0
  ) {
    throw new Error(
      `da-hash-preimage step 01 Arm 1 requires publishedLeafChunkUtxos carrying raw leaf chunks (${String(leafBytes.length)} bytes).`,
    );
  }
  const assembled: Buffer[] = [];
  for (const utxo of publishedLeafChunkUtxos) {
    if (utxo.datum == null) {
      throw new Error(
        `Leaf chunk UTxO ${outRefLabel(utxo)} is missing inline datum.`,
      );
    }
    const decoded = Data.from(utxo.datum);
    if (typeof decoded !== "string") {
      throw new Error(
        `Leaf chunk UTxO ${outRefLabel(utxo)} inline datum must be raw bytes.`,
      );
    }
    assembled.push(Buffer.from(decoded, "hex"));
  }
  const reconstructed = Buffer.concat(assembled);
  if (!reconstructed.equals(Buffer.from(leafBytes))) {
    throw new Error(
      `Published leaf chunks concatenate to ${String(reconstructed.length)} bytes that do not match committed leaf (${String(leafBytes.length)} bytes).`,
    );
  }
  return publishedLeafChunkUtxos;
};

export const prepareMembershipByHash = ({
  blueprint,
  network,
  txInclusion,
  publishedProofChunks,
  witnessReferenceScripts,
  label,
}: {
  readonly blueprint: unknown;
  readonly network: Network;
  readonly txInclusion: SubmitDaHashPreimageTxInclusion;
  readonly publishedProofChunks: readonly PublishedProofChunk[] | undefined;
  readonly witnessReferenceScripts:
    | FaultProofWitnessReferenceScripts
    | undefined;
  readonly label: string;
}) => {
  const carriedByChunks =
    publishedProofChunks !== undefined && publishedProofChunks.length > 0;
  if (!carriedByChunks) {
    return {
      referenceInputs: [] as readonly UTxO[],
      referenceScriptCandidates: [] as Array<{
        readonly role: string;
        readonly utxo: UTxO | undefined;
        readonly expectedScript: Script;
      }>,
      carriage: (): MembershipCarriage => ({
        RedeemerCarriedMembership: {
          membership_proof: txInclusion.txMembershipProof,
        },
      }),
      attachWithdrawal: <T>(tx: T): T => tx,
    };
  }
  const chunkedVerifyScript = chunkedVerifyWithdrawalScript(blueprint);
  const chunkedCarriage = witnessWithdrawalValidatorCarriage({
    script: chunkedVerifyScript,
    referenceUtxo: witnessReferenceScripts?.chunkedVerifyWithdraw,
    label: `${label} chunked verify`,
  });
  const rewardAddress = phasMembershipRewardAddress(
    network,
    chunkedVerifyScript,
  );
  return {
    referenceInputs: [
      ...publishedProofChunks.map((chunk) => chunk.utxo),
      ...chunkedCarriage.referenceInputs,
    ],
    referenceScriptCandidates: [
      {
        role: "V1 MPF chunked-verify withdrawal",
        utxo: witnessReferenceScripts?.chunkedVerifyWithdraw,
        expectedScript: chunkedVerifyScript,
      },
    ],
    carriage: (
      ctx: Parameters<BuildTxWithRedeemer>[0],
    ): MembershipCarriage => ({
      PublishedChunkMembership: [
        {
          ordered_chunk_reference_input_indices: builtChunkReferenceIndices({
            ctx,
            chunks: publishedProofChunks,
            label,
          }),
        },
      ],
    }),
    attachWithdrawal: (tx: ReturnType<LucidEvolution["newTx"]>) =>
      chunkedCarriage.attach(
        tx.withdraw(rewardAddress, 0n, ((ctx) =>
          chunkedMembershipClaimRedeemer({
            merkleRoot: txInclusion.transactionsPhasRoot,
            keyBytes: txInclusion.committedTxId,
            valueBytes: txInclusion.committedLeafValueCbor,
            orderedChunkReferenceInputIndices: builtChunkReferenceIndices({
              ctx,
              chunks: publishedProofChunks,
              label,
            }),
          })) satisfies BuildTxWithRedeemer),
      ),
  };
};

/** Builds Arm 1 (`OversizedLeafChunks`) for `593..60,000 B` committed leaves. */
export const buildDaHashPreimageStep01OversizedChunks = async (
  common: OversizedStep01Common & {
    readonly publishedLeafChunkUtxos: readonly UTxO[] | undefined;
  },
): Promise<DaHashPreimageStep01Build> => {
  const leafChunkUtxos = requirePublishedLeafChunks({
    leafBytes: common.leafBytes,
    publishedLeafChunkUtxos: common.publishedLeafChunkUtxos,
  });
  const valueHash = computeHash32(common.leafBytes).toString("hex");
  const membership = prepareMembershipByHash({
    blueprint: common.blueprint,
    network: common.network,
    txInclusion: common.txInclusion,
    publishedProofChunks: common.publishedProofChunks,
    witnessReferenceScripts: common.witnessReferenceScripts,
    label: "da-hash-preimage step 01 Arm 1",
  });
  const funding = await fundStep(common.lucid, { signer: common.signer });
  const referenceInputs = uniqueUtxos([
    common.hubOracleUtxo,
    common.stateQueueBlockUtxo,
    ...leafChunkUtxos,
    ...common.stepScriptCarriage.referenceInputs,
    ...membership.referenceInputs,
  ]);
  const step02Datum = Data.to(
    {
      fraud_prover: common.signer.paymentKeyHash,
      data: { verdict: common.evidence.verdict },
    },
    DaHashPreimageStep02Datum,
  );
  const step02OutputMatches = computationThreadOutputPredicate({
    address: common.secondStepAddress,
    datum: step02Datum,
    unit: common.threadToken.unit,
  });
  let resolvedLayout: DaHashPreimageStep01Layout | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, common.threadUtxo, "da-hash-preimage step 01");
    const layout: DaHashPreimageStep01Layout = {
      inputIndex: requireInputIndex(
        ctx,
        common.threadUtxo,
        "da-hash-preimage step 01",
      ),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        step02OutputMatches,
        "da-hash-preimage step 01 output",
      ),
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
            OversizedLeafChunks: {
              input_index: layout.inputIndex,
              output_index: layout.outputIndex,
              hub_ref_input_index: layout.hubOracleRefInputIndex,
              state_queue_node_ref_input_index:
                layout.stateQueueNodeRefInputIndex,
              native_tx_id: common.txInclusion.committedTxId,
              value_hash: valueHash,
              transactions_phas_root: common.txInclusion.transactionsPhasRoot,
              membership_by_hash: membership.carriage(ctx),
              chunk_ref_indices: leafChunkUtxos.map((utxo) =>
                requireReferenceInputIndex(
                  ctx,
                  utxo,
                  "da-hash-preimage step 01 leaf chunk",
                ),
              ),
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
      common.secondStepAddress,
      { kind: "inline", value: step02Datum },
      threadAssets,
    );
  const completedTx = common.stepScriptCarriage.attach(
    membership.attachWithdrawal(baseTx),
  );
  const signed = await completeStep(completedTx, funding);
  if (resolvedLayout === undefined) {
    throw new Error(
      "BuildTxWithRedeemer did not resolve da-hash-preimage step 01 Arm 1 layout.",
    );
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof da-hash-preimage step-01",
        utxo: common.referenceScriptUtxo,
        expectedScript: common.step01Script,
      },
      ...membership.referenceScriptCandidates,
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
    arm: "oversizedChunks",
    completedStep01: true,
  };
};
