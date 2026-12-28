import { MIDGARD_BLAKE2B_256_BLOCK_BYTES } from "@al-ft/midgard-core";
import { headerEventCount } from "@al-ft/midgard-sdk/core";
import {
  type Header,
  type MembershipCarriage,
  type Proof,
  ROOT_DOMAINS,
  type RootDomain,
} from "@al-ft/midgard-sdk/core";
import {
  compressBlake2b256Blocks,
  DA_HASH_PREIMAGE_BLAKE2B_DEFAULT_BATCH_BYTES,
  DA_HASH_PREIMAGE_COUNTED_ROOT_MAX_BYTES,
  type DaHashPreimageCountedRootDomainTag,
  type DaHashPreimageCountedRootFaultReason,
  type DaHashPreimageStep01OversizedBlake2bState,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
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
} from "../proof-chunk-carriage.js";
import { phasMembershipRewardAddress } from "../runtime.js";
import { type finishStep } from "../step-completion.js";
import {
  type FaultProofWitnessReferenceScripts,
  witnessWithdrawalValidatorCarriage,
} from "../witness-reference-scripts.js";

export type DaHashPreimageCountedRootSubArm =
  | "chunks"
  | "blake2b"
  | "inlineData";

export type SubmitDaHashPreimageCountedRootInclusion = Readonly<{
  domainTag: DaHashPreimageCountedRootDomainTag;
  keyCborHex: string;
  leafValueCborHex: string;
  phasRoot: string;
  membershipProof: Proof;
}>;

export type DaHashPreimageStep01CountedRootBuild = Readonly<{
  transaction: ReturnType<typeof finishStep>;
  nextThreadOutRef: string;
  domainTag: DaHashPreimageCountedRootDomainTag;
  subArm: DaHashPreimageCountedRootSubArm;
  reason: DaHashPreimageCountedRootFaultReason;
  completedStep01: boolean;
  oversizedBlake2bState?: DaHashPreimageStep01OversizedBlake2bState;
}>;

export const headerCommitmentForDomain = (
  header: Header,
  domainTag: DaHashPreimageCountedRootDomainTag,
): Readonly<{ domain: RootDomain; root: string; count: bigint }> => {
  switch (domainTag) {
    case 0:
      return {
        domain: ROOT_DOMAINS.deposits,
        root: header.depositsRoot,
        count: header.depositCount,
      };
    case 1:
      return {
        domain: ROOT_DOMAINS.withdrawals,
        root: header.withdrawalsRoot,
        count: header.withdrawalCount,
      };
    case 2:
      return {
        domain: ROOT_DOMAINS.forcedTransactionsV1,
        root: header.forcedTransactionsRoot,
        count: header.forcedTransactionCount,
      };
    case 3:
      return {
        domain: ROOT_DOMAINS.transitionTrace,
        root: header.transitionTraceRoot,
        count: headerEventCount(header),
      };
    case 4:
      return {
        domain: ROOT_DOMAINS.eventToStep,
        root: header.eventToStepRoot,
        count: headerEventCount(header),
      };
  }
};

/** Plans one Arm 3 `subArm 1` Blake2b-256 hop over an oversized counted-root leaf. */
export const planDaHashPreimageCountedRootBlake2bBatch = ({
  domainTag,
  leafBytes,
  chainingValue,
  cursor,
  batchBytes = DA_HASH_PREIMAGE_BLAKE2B_DEFAULT_BATCH_BYTES,
}: {
  readonly domainTag: DaHashPreimageCountedRootDomainTag;
  readonly leafBytes: Uint8Array;
  readonly chainingValue: Uint8Array;
  readonly cursor: number;
  readonly batchBytes?: number;
}) => {
  if (
    !Number.isSafeInteger(batchBytes) ||
    batchBytes <= 0 ||
    batchBytes % MIDGARD_BLAKE2B_256_BLOCK_BYTES !== 0
  ) {
    throw new Error(
      `da-hash-preimage Arm 3 subArm 1 blake2bBatchBytes must be a positive multiple of ${String(MIDGARD_BLAKE2B_256_BLOCK_BYTES)}.`,
    );
  }
  const maxValid = DA_HASH_PREIMAGE_COUNTED_ROOT_MAX_BYTES[domainTag];
  if (leafBytes.length <= maxValid) {
    throw new Error(
      `da-hash-preimage Arm 3 subArm 1 requires a leaf strictly larger than ${String(maxValid)} bytes for domainTag ${String(domainTag)}.`,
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

export const prepareCountedRootMembership = ({
  blueprint,
  network,
  inclusion,
  publishedProofChunks,
  witnessReferenceScripts,
  label,
}: {
  readonly blueprint: unknown;
  readonly network: Network;
  readonly inclusion: SubmitDaHashPreimageCountedRootInclusion;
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
          membership_proof: inclusion.membershipProof,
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
            merkleRoot: inclusion.phasRoot,
            keyBytes: inclusion.keyCborHex,
            valueBytes: inclusion.leafValueCborHex,
            orderedChunkReferenceInputIndices: builtChunkReferenceIndices({
              ctx,
              chunks: publishedProofChunks,
              label,
            }),
          })) satisfies BuildTxWithRedeemer),
      ),
  };
};
