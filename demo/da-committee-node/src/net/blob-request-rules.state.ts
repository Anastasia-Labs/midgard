/** How a `blob-by-id` request ended. `found` is a whole copy that matches
 * the id. */
export type BlobRequestOutcome =
  | "found"
  | "not_found"
  | "wrong_bytes"
  | "error";

/** Where a whole copy goes: to the member, which writes and checks it, or
 * to backfill, which writes it for a landed block. */
export type BlobCopyOwner = "member" | "landed";

/**
 * What the caller must do: open a `blob-by-id` request, abort one, send ids
 * on the peer's `blob-have` stream, hand the copy a request found to its
 * owner, tell backfill that the member wrote a blob it wants, or tell
 * backfill that no connected peer is left to ask for a blob.
 */
export type BlobRequestAction =
  | {
      readonly kind: "start";
      readonly request: number;
      readonly peer: string;
      readonly blobId: Uint8Array;
    }
  | { readonly kind: "abort"; readonly request: number }
  | {
      readonly kind: "announce";
      readonly peer: string;
      readonly blobIds: readonly Uint8Array[];
    }
  | {
      readonly kind: "deliver";
      readonly request: number;
      readonly to: BlobCopyOwner;
    }
  | { readonly kind: "landed_file"; readonly blobId: Uint8Array }
  | { readonly kind: "out_of_peers"; readonly blobId: Uint8Array };

/** The actions an event calls for, and when the rules next need to be told
 * the time: `undefined` while no open request can still turn its peer
 * suspect. */
export type BlobRequestStep = {
  readonly actions: readonly BlobRequestAction[];
  readonly wakeAt: number | undefined;
};

export type Peer = {
  connected: boolean;
  suspect: boolean;
  /** Announced ids, oldest first, each with the sequence number of its
   * first announcement. */
  readonly remembered: Map<string, number>;
  readonly requests: Set<number>;
  manifestPlaces: number;
};

export type WantedBlob = {
  readonly id: Uint8Array;
  readonly key: string;
  manifestOrder: number;
  readonly wantedAt: number;
  /** An accepted offer or manifest wants it: only peers that announced it
   * are asked, and its copy goes to the member. */
  live: boolean;
  /** Backfill wants it for a landed block: while it is not `live`, any
   * connected peer is asked and its copy goes to backfill. */
  landed: boolean;
  /** Backfill was told no connected peer is left to ask, and has not said
   * to try again since. */
  outOfPeers: boolean;
  /** Peers that served wrong bytes for it. */
  readonly refused: Set<string>;
  /** Peers whose request for it ended with an error or `not_found`, until
   * they announce it while it is `live` or backfill says to try again. */
  readonly spent: Set<string>;
  /** The open request at each peer. */
  readonly open: Map<string, number>;
};

/**
 * A whole copy handed to its owner, which has not finished with it: it
 * holds a place, and no other copy of the blob is handed out meanwhile, so
 * one owner at a time writes the blob's file. A copy to the member ends
 * with its entry checks; one to backfill when its file is written or
 * dropped.
 */
export type HandedCopy =
  | {
      readonly to: "member";
      /** Backfill wants the blob too and has not been told it is written. */
      landedWaits: boolean;
      written: boolean;
    }
  | { readonly to: "landed" };

export type OpenRequest = {
  readonly blob: WantedBlob;
  readonly peer: string;
  readonly startedAt: number;
  timedOut: boolean;
};

export type Candidate = {
  readonly peer: string;
  readonly suspect: boolean;
  readonly inFlight: number;
  readonly first: number;
};

export const keyOf = (blobId: Uint8Array): string =>
  Buffer.from(blobId).toString("hex");

export const inFlight = (peer: Peer): number =>
  peer.requests.size + peer.manifestPlaces;

export const hasHealthyRequest = (
  blob: WantedBlob,
  peers: ReadonlyMap<string, Peer>,
): boolean => {
  for (const peer of blob.open.keys()) {
    if (!peers.get(peer)!.suspect) return true;
  }
  return false;
};

/** Peers that are not suspect first, then the fewest requests in flight,
 * then the earliest announcement. */
export const isBefore = (left: Candidate, right: Candidate): boolean =>
  (Number(left.suspect) - Number(right.suspect) ||
    left.inFlight - right.inFlight ||
    left.first - right.first) < 0;

/**
 * The blobs backfill wants that no peer is left to ask for: every connected
 * peer, if any, served wrong bytes for them or is spent for them. A request
 * is open only at a connected peer that is neither, so none is open for
 * them. Each is told once until backfill says to try again.
 */
export function* outOfPeers(
  peers: ReadonlyMap<string, Peer>,
  wanted: Iterable<WantedBlob>,
): Generator<WantedBlob> {
  let connected: string[] | undefined;
  for (const blob of wanted) {
    if (!blob.landed || blob.outOfPeers) continue;
    connected ??= [...peers]
      .filter(([, state]) => state.connected)
      .map(([peer]) => peer);
    if (
      connected.every((peer) => blob.refused.has(peer) || blob.spent.has(peer))
    ) {
      yield blob;
    }
  }
}
