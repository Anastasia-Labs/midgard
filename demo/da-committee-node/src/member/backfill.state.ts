import type { DaBlobRef } from "@al-ft/midgard-core/da-messages";
import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";

import type { LandingComparison } from "../l1/landing.js";
import type { MemberBlobs } from "../net/member-network.js";
import type { HeldBlocks } from "../store/held-blocks.js";
import type { DaAvailabilityCommitmentAuthority } from "./commitment-authority.js";
import type { CommitteeMember } from "./committee-member.js";

export type BackfillOptions = {
  /** The wanted list, and the read of a header's queue rows. */
  readonly landing: Pick<
    LandingComparison,
    "oldestWanted" | "removeWanted" | "queueRow"
  >;
  readonly held: Pick<
    HeldBlocks,
    "lookup" | "hold" | "delete" | "deleteUnheld"
  >;
  readonly blobs: Pick<DaBlobStore, "read" | "writePending">;
  readonly network: Pick<
    MemberBlobs,
    | "receiveLanded"
    | "wantLanded"
    | "unwantLanded"
    | "tryAgain"
    | "landedWritten"
    | "landedDropped"
    | "connectedPeers"
    | "requestManifest"
  >;
  /** The member's block steps, and what it names, backfill's names among
   * them. */
  readonly member: Pick<CommitteeMember, "runBlockStep" | "isNamed">;
  /** The deployment identity and response geometry the member commits
   * under. */
  readonly commitment: DaAvailabilityCommitmentAuthority;
};

/** One manifest of a header, and which of its blobs have no file yet. */
export type Attempt = {
  readonly peer: string;
  readonly digest: string;
  readonly header: Buffer;
  readonly blobs: readonly DaBlobRef[];
  /** Each blob's length, by id in hex. */
  readonly lengths: ReadonlyMap<string, number>;
  readonly missing: Set<string>;
  /** `out_of_peers`: no peer was left to ask for one of its blobs, and the
   * same manifest from the next peer tries them again. `lie`: a blob's
   * length or the commitment is not what landed. */
  failed: "out_of_peers" | "lie" | undefined;
};

/** All that survives when a failed fetch yields its place. */
export type ManifestHistory = {
  /** `commitment_hash_v1` of the commitment that landed. */
  readonly daCommitment: Buffer;
  /** The peer asked last for the manifest. */
  lastPeer: string | undefined;
  /** Only the last rejected manifest digest per registered peer. */
  readonly lies: Map<string, string>;
};

export type Fetch = ManifestHistory & {
  readonly createdSlot: number;
  readonly headerHash: Buffer;
  /** Lowercase hex, as the wanted list keys it. */
  readonly key: string;
  /** The member holds the header under another commitment: that row goes,
   * once the landed row is final, before the hold. */
  replace: boolean;
  /** Slow manifest requests still in flight across polls. */
  awaiting: number;
  attempt: Attempt | undefined;
  ended: boolean;
};
