import type { DaCommitmentV1 } from "@al-ft/midgard-core/da-commitment";
import type { DaBlobRef } from "@al-ft/midgard-core/da-messages";
import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import type { NativeChildRpc } from "@al-ft/midgard-mpf-native";

import type { BlockCheckReasonCode } from "../da/block-check.js";
import type {
  MemberBlobOptions,
  MemberGossipOptions,
  MemberNetworkOptions,
} from "../net/member-network.js";
import { type DaSigner, signDaAttestationFromCbor } from "../signer.js";
import type {
  HeldBlock,
  HeldBlocks,
  HoldResult,
} from "../store/held-blocks.js";
import type { AccountingRefusal } from "./accounting.js";
import type { DaAvailabilityCommitmentAuthority } from "./commitment-authority.js";
import type { AccountedBlock } from "./producer-account.js";

/** The blocks the member refused since it started, at the per-header check
 * or in its accounting, and the reason of the last. */
export type MemberRejections = {
  readonly count: number;
  readonly lastReason: BlockCheckReasonCode | AccountingRefusal | undefined;
};

export type Commitment = {
  readonly commitment: DaCommitmentV1;
  readonly cbor: Buffer;
};

export const asError = (error: unknown): Error =>
  error instanceof Error ? error : new Error(String(error));

/** Whether the DA parameters on L1 are the ones the member signs under. */
export type DaParamsVerdict =
  | { readonly kind: "match" }
  | { readonly kind: "mismatch"; readonly reason: string }
  | { readonly kind: "unread"; readonly reason: string };

/** The member's libp2p node: its key, the registry, its addresses and,
 * for the network's own timer only, a clock. */
export type MemberNetworkSettings = Omit<
  MemberNetworkOptions,
  keyof MemberGossipOptions | keyof MemberBlobOptions | "deploymentFingerprint"
>;

export interface CommitteeMemberOptions {
  readonly network: MemberNetworkSettings;
  readonly deploymentFingerprint: string;
  readonly held: HeldBlocks;
  readonly blobs: DaBlobStore;
  readonly signer: DaSigner;
  readonly signerIndex: number;
  /** The deployment identity and response geometry of the commitment. */
  readonly commitment: DaAvailabilityCommitmentAuthority;
  /** The native trie builder for the per-header check. The member sets its
   * failure handler; the caller closes it. */
  readonly builder: NativeChildRpc;
  /** Whether the manifest window holds a header. */
  readonly manifestSlot: (blockTimeMs: bigint) => bigint | undefined;
  readonly daParamsVerdict: () => DaParamsVerdict;
  /** Called once, after the member stopped on a fault of its own. */
  readonly onFailure: (error: Error) => void;
  /** The check worker's entry; the package's built one by default. */
  readonly checkWorkerEntry?: URL;
  /** Whether another part of the node keeps a blob's file: the member's
   * `isNamed` asks it too. Backfill's names. */
  readonly alsoNamed?: (blobId: Uint8Array) => boolean;
}

export const hex = (bytes: Uint8Array): string =>
  Buffer.from(bytes).toString("hex");

const sameBlobs = (a: readonly DaBlobRef[], b: readonly DaBlobRef[]): boolean =>
  a.length === b.length &&
  a.every(
    (blob, index) =>
      blob.byteLength === b[index]!.byteLength &&
      Buffer.compare(blob.blobId, b[index]!.blobId) === 0,
  );

/** Resolves the signature to publish for an already-held block, re-signing
 * unlanded blocks when retried with a newer `blockTimeMs`. */
export const resolveHeldBlockSignature = async (
  options: Pick<
    CommitteeMemberOptions,
    "held" | "signer" | "signerIndex" | "daParamsVerdict"
  >,
  block: AccountedBlock,
  row: HeldBlock,
): Promise<{
  readonly resigned: boolean;
  readonly signature: Buffer | null;
}> => {
  if (row.signature === null || !sameBlobs(row.blobs, block.blobs))
    return { resigned: false, signature: null };
  if (row.signedBlockTimeMs === block.blockTimeMs)
    return { resigned: false, signature: row.signature };
  if (row.landed || options.daParamsVerdict().kind !== "match")
    return { resigned: false, signature: null };
  const result: HoldResult = await options.held.resign(
    {
      headerHash: block.headerHash,
      commitment: row.commitment,
      blockSlot: block.blockSlot,
      blockTimeMs: block.blockTimeMs,
    },
    () =>
      Promise.resolve(
        Buffer.from(
          signDaAttestationFromCbor({
            signer: options.signer,
            signerIndex: options.signerIndex,
            commitmentCbor: row.commitment,
            blockTimeMs: block.blockTimeMs,
          }),
          "hex",
        ).subarray(1),
      ),
  );
  return {
    resigned: result.kind === "held",
    signature:
      result.kind === "held" || result.kind === "already_held"
        ? result.signature
        : null,
  };
};
