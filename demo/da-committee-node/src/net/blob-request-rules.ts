import {
  DA_HOLD_BACK_BLOBS,
  DA_PEER_MAX_REQUESTS_IN_FLIGHT,
  DA_PEER_REMEMBERED_BLOB_IDS,
  DA_SUSPECT_AFTER_MS,
} from "@al-ft/midgard-core/da-blob";

/** How a `blob-by-id` request ended. `found` is a whole copy that matches
 * the id. */
export type BlobRequestOutcome =
  | "found"
  | "not_found"
  | "wrong_bytes"
  | "error";

/** What the caller must do: open a `blob-by-id` request, abort one, or send
 * ids on the peer's `blob-have` stream. */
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
    };

/** The actions an event calls for, and when the rules next need to be told
 * the time: `undefined` while no open request can still turn its peer
 * suspect. */
export type BlobRequestStep = {
  readonly actions: readonly BlobRequestAction[];
  readonly wakeAt: number | undefined;
};

type Peer = {
  connected: boolean;
  suspect: boolean;
  /** Announced ids, oldest first, each with the sequence number of its
   * first announcement. */
  readonly remembered: Map<string, number>;
  readonly requests: Set<number>;
  manifestPlaces: number;
};

type WantedBlob = {
  readonly id: Uint8Array;
  readonly key: string;
  manifestOrder: number;
  readonly wantedAt: number;
  /** Peers that served wrong bytes for it. */
  readonly refused: Set<string>;
  /** Peers whose request for it ended with an error or `not_found` and that
   * have not announced it since. */
  readonly spent: Set<string>;
  /** The open request at each peer. */
  readonly open: Map<string, number>;
};

type OpenRequest = {
  readonly blob: WantedBlob;
  readonly peer: string;
  readonly startedAt: number;
  timedOut: boolean;
};

type Candidate = {
  readonly peer: string;
  readonly suspect: boolean;
  readonly inFlight: number;
  readonly first: number;
};

const keyOf = (blobId: Uint8Array): string =>
  Buffer.from(blobId).toString("hex");

const inFlight = (peer: Peer): number =>
  peer.requests.size + peer.manifestPlaces;

/** Peers that are not suspect first, then the fewest requests in flight,
 * then the earliest announcement. */
const isBefore = (left: Candidate, right: Candidate): boolean =>
  (Number(left.suspect) - Number(right.suspect) ||
    left.inFlight - right.inFlight ||
    left.first - right.first) < 0;

/**
 * The member's request rules for blobs. It does no I/O, holds no timer and
 * reads no clock: each event carries the current time and returns the
 * actions to take and when to call `tick` next.
 *
 * Every event first applies the time: a request open `DA_SUSPECT_AFTER_MS`
 * makes its peer suspect, once. Then it applies the event, then starts the
 * requests the rules allow, most urgent blob first.
 */
export class BlobRequestRules {
  private readonly peers = new Map<string, Peer>();
  private readonly wanted = new Map<string, WantedBlob>();
  /** Blobs whose whole copy arrived and whose entry checks have not ended. */
  private readonly awaitingChecks = new Set<string>();
  private readonly requests = new Map<number, OpenRequest>();
  private nextRequest = 1;
  private nextAnnouncement = 0;
  private nextWant = 0;

  /** A connection to `peer` opened. `held` lists the ids the member holds,
   * oldest first; the newest `DA_PEER_REMEMBERED_BLOB_IDS` are announced. */
  connected(
    peer: string,
    held: readonly Uint8Array[],
    now: number,
  ): BlobRequestStep {
    return this.run(now, (actions) => {
      this.peer(peer).connected = true;
      if (held.length > 0) {
        actions.push({
          kind: "announce",
          peer,
          blobIds: held.slice(-DA_PEER_REMEMBERED_BLOB_IDS),
        });
      }
    });
  }

  /** The connection to `peer` closed: what it announced is forgotten, and
   * its open requests are aborted and end as errors. */
  disconnected(peer: string, now: number): BlobRequestStep {
    return this.run(now, (actions) => {
      const state = this.peer(peer);
      state.connected = false;
      state.remembered.clear();
      for (const request of state.requests) {
        actions.push({ kind: "abort", request });
        this.end(request, "error", now, actions);
      }
    });
  }

  /** `peer` announced it holds these blobs. */
  announced(
    peer: string,
    blobIds: readonly Uint8Array[],
    now: number,
  ): BlobRequestStep {
    return this.run(now, () => {
      const { remembered } = this.peer(peer);
      for (const blobId of blobIds) {
        const key = keyOf(blobId);
        const first = remembered.get(key) ?? this.nextAnnouncement++;
        remembered.delete(key);
        remembered.set(key, first);
        if (remembered.size > DA_PEER_REMEMBERED_BLOB_IDS) {
          remembered.delete(remembered.keys().next().value!);
        }
        this.wanted.get(key)?.spent.delete(peer);
      }
    });
  }

  /**
   * An accepted offer or manifest names a blob the member does not hold.
   * `manifestOrder` is the place of the earliest accepted manifest that
   * names it, lower first; `undefined` while only offers name it. Blobs only
   * offers name come after every blob a manifest names, in the order they
   * became wanted. Wanting a blob again keeps the lower place.
   */
  want(
    blobId: Uint8Array,
    manifestOrder: number | undefined,
    now: number,
  ): BlobRequestStep {
    return this.run(now, () => {
      const key = keyOf(blobId);
      const order = manifestOrder ?? Number.POSITIVE_INFINITY;
      const blob = this.wanted.get(key);
      if (blob !== undefined) {
        blob.manifestOrder = Math.min(blob.manifestOrder, order);
      } else if (!this.awaitingChecks.has(key)) {
        this.wanted.set(key, {
          id: blobId,
          key,
          manifestOrder: order,
          wantedAt: this.nextWant++,
          refused: new Set(),
          spent: new Set(),
          open: new Map(),
        });
      }
    });
  }

  /** No accepted offer or manifest needs the blob any more: its requests
   * are aborted and what the rules kept about it is forgotten. */
  unwant(blobId: Uint8Array, now: number): BlobRequestStep {
    return this.run(now, (actions) => {
      const blob = this.wanted.get(keyOf(blobId));
      if (blob === undefined) {
        return;
      }
      for (const request of blob.open.values()) {
        actions.push({ kind: "abort", request });
        this.forget(request);
      }
      this.wanted.delete(blob.key);
    });
  }

  /** A request ended. One the rules already aborted is ignored. After
   * `found` the copy holds a place until `checked`. */
  ended(
    request: number,
    outcome: BlobRequestOutcome,
    now: number,
  ): BlobRequestStep {
    return this.run(now, (actions) => {
      if (this.requests.has(request)) {
        this.end(request, outcome, now, actions);
      }
    });
  }

  /** The blob's bytes are written to a file: it is announced to every
   * connected peer that has not announced it. */
  written(blobId: Uint8Array, now: number): BlobRequestStep {
    return this.run(now, (actions) => {
      const key = keyOf(blobId);
      for (const [peer, state] of this.peers) {
        if (state.connected && !state.remembered.has(key)) {
          actions.push({ kind: "announce", peer, blobIds: [blobId] });
        }
      }
    });
  }

  /** The entry checks of a blob that arrived have ended, whatever they
   * found: it no longer holds a place. */
  checked(blobId: Uint8Array, now: number): BlobRequestStep {
    return this.run(now, () => {
      this.awaitingChecks.delete(keyOf(blobId));
    });
  }

  /** Time passed. */
  tick(now: number): BlobRequestStep {
    return this.run(now, () => undefined);
  }

  /** Takes one of `peer`'s request places for a `manifest-by-header`
   * request; false when the peer is not connected or has none free. */
  takeManifestPlace(peer: string): boolean {
    const state = this.peers.get(peer);
    if (
      state === undefined ||
      !state.connected ||
      inFlight(state) >= DA_PEER_MAX_REQUESTS_IN_FLIGHT
    ) {
      return false;
    }
    state.manifestPlaces += 1;
    return true;
  }

  /** Returns a place `takeManifestPlace` took. */
  releaseManifestPlace(peer: string, now: number): BlobRequestStep {
    return this.run(now, () => {
      this.peer(peer).manifestPlaces -= 1;
    });
  }

  private run(
    now: number,
    event: (actions: BlobRequestAction[]) => void,
  ): BlobRequestStep {
    for (const request of this.requests.values()) {
      if (!request.timedOut && now - request.startedAt >= DA_SUSPECT_AFTER_MS) {
        request.timedOut = true;
        this.peer(request.peer).suspect = true;
      }
    }
    const actions: BlobRequestAction[] = [];
    event(actions);
    this.startRequests(actions, now);
    let wakeAt: number | undefined;
    for (const request of this.requests.values()) {
      if (!request.timedOut) {
        const at = request.startedAt + DA_SUSPECT_AFTER_MS;
        wakeAt = wakeAt === undefined ? at : Math.min(wakeAt, at);
      }
    }
    return { actions, wakeAt };
  }

  private peer(peer: string): Peer {
    let state = this.peers.get(peer);
    if (state === undefined) {
      state = {
        connected: false,
        suspect: false,
        remembered: new Map(),
        requests: new Set(),
        manifestPlaces: 0,
      };
      this.peers.set(peer, state);
    }
    return state;
  }

  private end(
    request: number,
    outcome: BlobRequestOutcome,
    now: number,
    actions: BlobRequestAction[],
  ): void {
    const { blob, peer, startedAt } = this.forget(request);
    const state = this.peer(peer);
    if (outcome !== "found") {
      state.suspect = true;
      (outcome === "wrong_bytes" ? blob.refused : blob.spent).add(peer);
      return;
    }
    if (now - startedAt < DA_SUSPECT_AFTER_MS) {
      state.suspect = false;
    }
    for (const other of blob.open.values()) {
      actions.push({ kind: "abort", request: other });
      this.forget(other);
    }
    this.wanted.delete(blob.key);
    this.awaitingChecks.add(blob.key);
  }

  private forget(request: number): OpenRequest {
    const open = this.requests.get(request)!;
    this.requests.delete(request);
    this.peer(open.peer).requests.delete(request);
    open.blob.open.delete(open.peer);
    return open;
  }

  private startRequests(actions: BlobRequestAction[], now: number): void {
    // Places taken: copies waiting for their checks, and blobs in flight at
    // a peer that is not suspect. A blob in flight only at suspects is not
    // counted and may be asked again.
    let holding = this.awaitingChecks.size;
    const waiting: WantedBlob[] = [];
    for (const blob of this.wanted.values()) {
      if ([...blob.open.keys()].some((peer) => !this.peer(peer).suspect)) {
        holding += 1;
      } else {
        waiting.push(blob);
      }
    }
    waiting.sort(
      (left, right) =>
        left.manifestOrder - right.manifestOrder ||
        left.wantedAt - right.wantedAt,
    );
    for (const blob of waiting) {
      if (holding >= DA_HOLD_BACK_BLOBS) {
        return;
      }
      const peer = this.choosePeer(blob);
      if (peer === undefined) {
        continue;
      }
      const request = this.nextRequest++;
      this.requests.set(request, {
        blob,
        peer,
        startedAt: now,
        timedOut: false,
      });
      this.peer(peer).requests.add(request);
      blob.open.set(peer, request);
      actions.push({ kind: "start", request, peer, blobId: blob.id });
      if (!this.peer(peer).suspect) {
        holding += 1;
      }
    }
  }

  /**
   * The peer to ask for a blob: connected, it announced the blob, it never
   * served wrong bytes for it, it is not spent for it and it has a free
   * place. A blob already in flight, at suspects, is asked again only of a
   * peer that is not suspect, so never of a peer it is open at.
   */
  private choosePeer(blob: WantedBlob): string | undefined {
    let best: Candidate | undefined;
    for (const [peer, state] of this.peers) {
      const first = state.remembered.get(blob.key);
      if (
        first === undefined ||
        !state.connected ||
        inFlight(state) >= DA_PEER_MAX_REQUESTS_IN_FLIGHT ||
        blob.refused.has(peer) ||
        blob.spent.has(peer) ||
        (state.suspect && blob.open.size > 0)
      ) {
        continue;
      }
      const candidate = {
        peer,
        suspect: state.suspect,
        inFlight: inFlight(state),
        first,
      };
      if (best === undefined || isBefore(candidate, best)) {
        best = candidate;
      }
    }
    return best?.peer;
  }
}
