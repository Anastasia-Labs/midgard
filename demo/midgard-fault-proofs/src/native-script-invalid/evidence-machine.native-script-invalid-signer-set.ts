import {
  appendMidgardValidationMerkleLeaf,
  buildMidgardValidationMerkleMembershipIndex,
  decodeMidgardAddressWitnessItem,
  emptyMidgardValidationMerkleFrontier,
  hashMidgardSignerLeaf,
  type MidgardNativeScript,
  type MidgardValidationMerkleFrontier,
} from "@al-ft/midgard-core";
import { type FrontierPeak, type SignerSetProof } from "@al-ft/midgard-sdk/da";
import {
  missingSignatureFieldWalkCheckpoint,
  missingSignatureVkeyHash,
  verifyAddressWitness,
} from "@al-ft/midgard-sdk/fraud-proof";

export const NATIVE_SCRIPT_INVALID_DIRECT_SIGNER_LIMIT = 28;

export const NATIVE_SCRIPT_INVALID_SIGNER_START_BATCH = 16;

export const NATIVE_SCRIPT_INVALID_SIGNER_RESUME_BATCH = 16;

export const NATIVE_SCRIPT_INVALID_SIGNER_FINALIZE_BATCH = 16;

export const NATIVE_SCRIPT_INVALID_NODE_BATCH = 16;

export const NATIVE_SCRIPT_INVALID_DIRECT_SCRIPT_BYTES_LIMIT = 1_024;

export const NATIVE_SCRIPT_INVALID_DIRECT_DEPTH_LIMIT = 16;

export const NATIVE_SCRIPT_INVALID_DIRECT_NODE_LIMIT = 32;

export const measureMidgardNativeScriptShape = (
  script: MidgardNativeScript,
): Readonly<{ depth: number; nodeCount: number }> => {
  let maxDepth = 0;
  let nodeCount = 0;
  const stack: {
    readonly script: MidgardNativeScript;
    readonly depth: number;
  }[] = [{ script, depth: 1 }];
  while (stack.length > 0) {
    const current = stack.pop()!;
    nodeCount += 1;
    if (current.depth > maxDepth) maxDepth = current.depth;
    if (
      current.script.type === "all" ||
      current.script.type === "any" ||
      current.script.type === "atLeast"
    ) {
      for (const child of current.script.scripts) {
        stack.push({ script: child, depth: current.depth + 1 });
      }
    }
  }
  return Object.freeze({ depth: maxDepth, nodeCount });
};

export const nativeScriptInvalidUsesDirectRoute = ({
  signerCount,
  scriptBytes,
  scriptDepth = 1,
  scriptNodeCount = 1,
}: {
  readonly signerCount: number;
  readonly scriptBytes: number;
  readonly scriptDepth?: number;
  readonly scriptNodeCount?: number;
}): boolean =>
  signerCount <= NATIVE_SCRIPT_INVALID_DIRECT_SIGNER_LIMIT &&
  scriptBytes <= NATIVE_SCRIPT_INVALID_DIRECT_SCRIPT_BYTES_LIMIT &&
  scriptDepth <= NATIVE_SCRIPT_INVALID_DIRECT_DEPTH_LIMIT &&
  scriptNodeCount <= NATIVE_SCRIPT_INVALID_DIRECT_NODE_LIMIT;

export const assertNativeScriptInvalidDirectRoute = (signerCount: number) => {
  if (signerCount > NATIVE_SCRIPT_INVALID_DIRECT_SIGNER_LIMIT) {
    throw new Error(
      `native-script-invalid: direct signer limit is ${NATIVE_SCRIPT_INVALID_DIRECT_SIGNER_LIMIT.toString()}; use the staged route`,
    );
  }
};

const exactSignerHashes = (
  addressWitnessItems: readonly Uint8Array[],
  verifiedTxId?: string,
): readonly Buffer[] => {
  const hashes: Buffer[] = [];
  for (const item of addressWitnessItems) {
    const witness = decodeMidgardAddressWitnessItem(item);
    if (
      verifiedTxId !== undefined &&
      !verifyAddressWitness({
        txId: verifiedTxId,
        witness: {
          verification_key: Buffer.from(witness.verificationKey).toString(
            "hex",
          ),
          signature: Buffer.from(witness.signature).toString("hex"),
        },
      })
    )
      continue;
    const hash = Buffer.from(
      missingSignatureVkeyHash(
        Buffer.from(witness.verificationKey).toString("hex"),
      ),
      "hex",
    );
    const previous = hashes.at(-1);
    if (previous !== undefined && Buffer.compare(previous, hash) > 0) {
      throw new Error(
        "native-script-invalid: address-witness signer hashes are not canonical",
      );
    }
    if (previous === undefined || !previous.equals(hash)) hashes.push(hash);
  }
  return hashes;
};

const frontierWire = (
  frontier: MidgardValidationMerkleFrontier,
): FrontierPeak[] =>
  frontier.peaks.map((peak) => ({
    height: BigInt(peak.height),
    hash: Buffer.from(peak.hash).toString("hex"),
  }));

export type NativeScriptInvalidSignerScanState = Readonly<{
  checkpointBytes: string;
  checkpointHash: string;
  previousSignerHash: string;
  signerCount: bigint;
  signerPeaks: readonly FrontierPeak[];
  nextItemIndex: number;
  complete: boolean;
}>;

export const resolveNativeScriptInvalidSignerCheckpoint = ({
  txId,
  itemCount,
  totalLength,
  committedHash,
}: {
  readonly txId: string;
  readonly itemCount: number;
  readonly totalLength: number;
  readonly committedHash: string;
}) => {
  missingSignatureFieldWalkCheckpoint({
    txId,
    itemCount,
    totalLength,
    nextItemIndex: 0,
  });
  if (committedHash === "") return null;
  if (!/^[0-9a-f]{64}$/u.test(committedHash)) {
    throw new Error(
      "native-script-invalid checkpoint commitment must be 32-byte lowercase hex",
    );
  }
  if (itemCount <= NATIVE_SCRIPT_INVALID_SIGNER_START_BATCH) {
    const terminal = missingSignatureFieldWalkCheckpoint({
      txId,
      itemCount,
      totalLength,
      nextItemIndex: itemCount,
    });
    if (terminal.checkpointHash === committedHash) return terminal;
  }
  for (
    let cursor = NATIVE_SCRIPT_INVALID_SIGNER_START_BATCH;
    cursor < itemCount;
    cursor += NATIVE_SCRIPT_INVALID_SIGNER_RESUME_BATCH
  ) {
    const candidate = missingSignatureFieldWalkCheckpoint({
      txId,
      itemCount,
      totalLength,
      nextItemIndex: cursor,
    });
    if (candidate.checkpointHash === committedHash) return candidate;
  }
  throw new Error(
    "native-script-invalid checkpoint commitment is not reachable by the deterministic signer scan schedule",
  );
};

export const nativeScriptInvalidSignerScanState = ({
  txId,
  addressWitnessItems,
  totalLength,
  committedCheckpointHash = "",
  batchSize = NATIVE_SCRIPT_INVALID_SIGNER_RESUME_BATCH,
  verifySignatures = false,
}: {
  readonly txId: string;
  readonly addressWitnessItems: readonly Uint8Array[];
  readonly totalLength: number;
  readonly committedCheckpointHash?: string;
  readonly batchSize?: number;
  readonly verifySignatures?: boolean;
}): NativeScriptInvalidSignerScanState => {
  const current = resolveNativeScriptInvalidSignerCheckpoint({
    txId,
    itemCount: addressWitnessItems.length,
    totalLength,
    committedHash: committedCheckpointHash,
  });
  const currentIndex = current?.nextItemIndex ?? 0;
  const remaining = addressWitnessItems.length - currentIndex;
  if (
    !Number.isSafeInteger(batchSize) ||
    batchSize < 0 ||
    (batchSize === 0 && (current === null || remaining > 0)) ||
    batchSize > NATIVE_SCRIPT_INVALID_SIGNER_RESUME_BATCH
  ) {
    throw new Error("native-script-invalid: signer batch size must be 1..16");
  }
  const nextItemIndex = Math.min(
    addressWitnessItems.length,
    currentIndex + batchSize,
  );
  const signerHashes = exactSignerHashes(
    addressWitnessItems.slice(0, nextItemIndex),
    verifySignatures ? txId : undefined,
  );
  const frontier = signerHashes.reduce(
    (currentFrontier, signerHash) =>
      appendMidgardValidationMerkleLeaf(
        currentFrontier,
        hashMidgardSignerLeaf(signerHash),
      ),
    emptyMidgardValidationMerkleFrontier(),
  );
  const checkpoint = missingSignatureFieldWalkCheckpoint({
    txId,
    itemCount: addressWitnessItems.length,
    totalLength,
    nextItemIndex,
  });
  return {
    checkpointBytes: checkpoint.checkpointCbor,
    checkpointHash: checkpoint.checkpointHash,
    previousSignerHash: signerHashes.at(-1)?.toString("hex") ?? "",
    signerCount: BigInt(signerHashes.length),
    signerPeaks: frontierWire(frontier),
    nextItemIndex,
    complete: nextItemIndex === addressWitnessItems.length,
  };
};

export type NativeScriptInvalidSignerSet = Readonly<{
  hashes: readonly Buffer[];
  frontier: MidgardValidationMerkleFrontier;
  proofFor: (signerHash: Uint8Array) => SignerSetProof;
}>;

export const nativeScriptInvalidSignerSet = (
  addressWitnessItems: readonly Uint8Array[],
  verifiedTxId?: string,
): NativeScriptInvalidSignerSet => {
  const hashes = exactSignerHashes(addressWitnessItems, verifiedTxId);
  const leafHashes = hashes.map(hashMidgardSignerLeaf);
  const membership = buildMidgardValidationMerkleMembershipIndex(leafHashes);
  // `NativeScriptInvalid.hs:psignerHoldsStep05` verifies every proof directly
  // against the step-05 datum's `signer_peaks` and ignores the proof's own
  // `peaks` field; leaving it empty keeps step-05 redeemers compact.
  const peaks: FrontierPeak[] = [];
  const proofFor = (raw: Uint8Array): SignerSetProof => {
    const signerHash = Buffer.from(raw);
    if (signerHash.length !== 28) {
      throw new Error("native-script-invalid: signer query must be 28 bytes");
    }
    const insertionIndex = hashes.findIndex(
      (candidate) => Buffer.compare(candidate, signerHash) >= 0,
    );
    if (insertionIndex >= 0 && hashes[insertionIndex]!.equals(signerHash)) {
      const exact = membership.membershipAt(insertionIndex);
      return {
        SignerMembershipProof: {
          peaks,
          signer_index: BigInt(insertionIndex),
          siblings: exact.siblings.map((value) =>
            Buffer.from(value).toString("hex"),
          ),
        },
      };
    }
    if (hashes.length === 0) return { EmptySignerSetProof: { peaks } };
    if (insertionIndex === 0) {
      const exact = membership.membershipAt(0);
      return {
        SignerBelowFirstProof: {
          peaks,
          first_signer_hash: hashes[0]!.toString("hex"),
          siblings: exact.siblings.map((value) =>
            Buffer.from(value).toString("hex"),
          ),
        },
      };
    }
    if (insertionIndex === -1) {
      const lastIndex = hashes.length - 1;
      const exact = membership.membershipAt(lastIndex);
      return {
        SignerAboveLastProof: {
          peaks,
          last_signer_hash: hashes[lastIndex]!.toString("hex"),
          siblings: exact.siblings.map((value) =>
            Buffer.from(value).toString("hex"),
          ),
        },
      };
    }
    const lowerIndex = insertionIndex - 1;
    const lower = membership.membershipAt(lowerIndex);
    const upper = membership.membershipAt(insertionIndex);
    return {
      SignerBetweenProof: {
        peaks,
        lower_index: BigInt(lowerIndex),
        lower_signer_hash: hashes[lowerIndex]!.toString("hex"),
        lower_siblings: lower.siblings.map((value) =>
          Buffer.from(value).toString("hex"),
        ),
        upper_signer_hash: hashes[insertionIndex]!.toString("hex"),
        upper_siblings: upper.siblings.map((value) =>
          Buffer.from(value).toString("hex"),
        ),
      },
    };
  };
  return { hashes, frontier: membership.frontier, proofFor };
};
