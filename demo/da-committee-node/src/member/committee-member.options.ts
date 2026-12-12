import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import type { NativeChildRpc } from "@al-ft/midgard-mpf-native";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data as LucidData } from "@lucid-evolution/lucid";

import type {
  MemberBlobOptions,
  MemberGossipOptions,
  MemberNetworkOptions,
} from "../net/member-network.js";
import type { DaSigner } from "../signer.js";
import type { HeldBlocks } from "../store/held-blocks.js";
import type { DaAvailabilityCommitmentAuthority } from "./commitment-authority.js";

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
  readonly inManifestWindow: (header: Uint8Array) => boolean;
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

/** The header's `block_slot`, or `undefined` for bytes that are no
 * header. */
export const blockSlotOf = (header: Uint8Array): bigint | undefined => {
  try {
    return LucidData.from(hex(header), SDK.Header).blockSlot;
  } catch {
    return undefined;
  }
};
