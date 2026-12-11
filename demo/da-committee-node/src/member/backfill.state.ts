import type { DaBlobRef } from "@al-ft/midgard-core/da-messages";
import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";

import type { LandingComparison } from "../l1/landing.js";
import type { MemberBlobs } from "../net/member-network.js";
import type { DaAvailabilityCommitmentAuthority } from "../peer/signatures.js";
import type { HeldBlocks } from "../store/held-blocks.js";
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
  readonly bytes: Buffer;
  readonly header: Buffer;
  readonly blockSlot: bigint;
  readonly blobs: readonly DaBlobRef[];
  /** Each blob's length, by id in hex. */
  readonly lengths: ReadonlyMap<string, number>;
  readonly missing: Set<string>;
  /** `out_of_peers`: no peer was left to ask for one of its blobs, and the
   * same manifest from the next peer tries them again. `lie`: a blob's
   * length or the commitment is not what landed; it is never taken again. */
  failed: "out_of_peers" | "lie" | undefined;
  /** Its commitment and hold are queued or running: its blobs stay named
   * until they end, so no delete takes a file the hold moves. */
  committing: boolean;
};

export type Fetch = {
  readonly headerHash: Buffer;
  /** Lowercase hex, as the wanted list keys it. */
  readonly key: string;
  /** `commitment_hash_v1` of the commitment that landed. */
  readonly daCommitment: Buffer;
  /** The member holds the header under another commitment: that row goes,
   * once the landed row is final, before the hold. */
  replace: boolean;
  /** The peer asked last for the manifest. */
  lastPeer: string | undefined;
  attempt: Attempt | undefined;
  /** Manifests that failed as lies. */
  readonly lies: Buffer[];
  ended: boolean;
};
