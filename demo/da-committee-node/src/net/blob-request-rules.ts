import {
  DA_HOLD_BACK_BLOBS,
  DA_PEER_MAX_REQUESTS_IN_FLIGHT,
  DA_PEER_REMEMBERED_BLOB_IDS,
  DA_SUSPECT_AFTER_MS,
} from "@al-ft/midgard-core/da-blob";

import {
  type BlobCopyOwner,
  type BlobRequestAction,
  type BlobRequestOutcome,
  type BlobRequestStep,
  type Candidate,
  type HandedCopy,
  hasHealthyRequest,
  inFlight,
  isBefore,
  keyOf,
  type OpenRequest,
  outOfPeers,
  type Peer,
  type WantedBlob,
} from "./blob-request-rules.state.js";

export type {
  BlobCopyOwner,
  BlobRequestAction,
  BlobRequestOutcome,
  BlobRequestStep,
};

/**
 * The member's request rules for blobs. It does no I/O, holds no timer and
 * reads no clock: each event carries the current time and returns the
 * actions to take and when to call `tick` next.
 *
 * Every event first applies the time: a request open `DA_SUSPECT_AFTER_MS`
 * makes its peer suspect, once. Then it applies the event, then starts the
 * requests the rules allow, most urgent blob first, then tells backfill of
 * the blobs it wants that no connected peer is left to ask for.
 *
 * A blob is wanted by the member (an accepted offer or manifest names it),
 * by backfill (a landed block names it), or both. The member's blobs go
 * first and are asked only of peers that announced them; a blob only
 * backfill wants may be asked of any connected peer.
 */
export class BlobRequestRules {
  private readonly peers = new Map<string, Peer>();
  private readonly wanted = new Map<string, WantedBlob>();
  /** Whole copies whose owner has not finished with them. */
  private readonly copies = new Map<string, HandedCopy>();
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
        const blob = this.wanted.get(key);
        if (blob?.live) {
          blob.spent.delete(peer);
        }
      }
    });
  }

  /**
   * An accepted offer or manifest names a blob the member does not hold.
   * `manifestOrder` is the place of the earliest accepted manifest that
   * names it, lower first; `undefined` while only offers name it. Blobs only
   * offers name come after every blob a manifest names, in the order they
   * became wanted. Wanting a blob again keeps the lower place. A blob whose
   * copy backfill is writing is asked for once that copy ends.
   */
  want(
    blobId: Uint8Array,
    manifestOrder: number | undefined,
    now: number,
  ): BlobRequestStep {
    return this.run(now, () => {
      if (this.copies.get(keyOf(blobId))?.to === "member") {
        return;
      }
      const blob = this.wantedBlob(blobId);
      blob.live = true;
      blob.manifestOrder = Math.min(
        blob.manifestOrder,
        manifestOrder ?? Number.POSITIVE_INFINITY,
      );
    });
  }

  /** No accepted offer or manifest needs the blob any more: unless backfill
   * wants it, its requests are aborted and what the rules kept about it is
   * forgotten. */
  unwant(blobId: Uint8Array, now: number): BlobRequestStep {
    return this.run(now, (actions) => {
      const blob = this.wanted.get(keyOf(blobId));
      if (blob !== undefined) {
        blob.live = false;
        this.forgetUnwanted(blob, actions);
      }
    });
  }

  /** Backfill wants a blob for a landed block. When the member has the copy
   * already, backfill is told once the member wrote it. */
  wantLanded(blobId: Uint8Array, now: number): BlobRequestStep {
    return this.run(now, (actions) => {
      const copy = this.copies.get(keyOf(blobId));
      if (copy?.to === "member") {
        if (copy.written) {
          actions.push({ kind: "landed_file", blobId });
        } else {
          copy.landedWaits = true;
        }
      } else if (copy === undefined) {
        this.wantedBlob(blobId).landed = true;
      }
    });
  }

  /** Backfill no longer wants the blob. */
  unwantLanded(blobId: Uint8Array, now: number): BlobRequestStep {
    return this.run(now, (actions) => {
      const key = keyOf(blobId);
      const copy = this.copies.get(key);
      if (copy?.to === "member") {
        copy.landedWaits = false;
      }
      const blob = this.wanted.get(key);
      if (blob !== undefined) {
        blob.landed = false;
        blob.outOfPeers = false;
        this.forgetUnwanted(blob, actions);
      }
    });
  }

  /** Backfill says to try again: every peer that ended a request for the
   * blob with an error or `not_found` may be asked again. A peer that served
   * wrong bytes for it never is. */
  tryAgain(blobId: Uint8Array, now: number): BlobRequestStep {
    return this.run(now, () => {
      const blob = this.wanted.get(keyOf(blobId));
      if (blob !== undefined) {
        blob.spent.clear();
        blob.outOfPeers = false;
      }
    });
  }

  /** A request ended. One the rules already aborted is ignored. After
   * `found` the copy goes to its owner and holds a place until the owner
   * finishes with it. */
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

  /** The member wrote a blob from its copy to a file: it is announced to
   * every connected peer that has not announced it, and backfill is told
   * if it wants the blob. */
  written(blobId: Uint8Array, now: number): BlobRequestStep {
    return this.run(now, (actions) => {
      this.announce(blobId, actions);
      const copy = this.copies.get(keyOf(blobId));
      if (copy?.to === "member") {
        copy.written = true;
        if (copy.landedWaits) {
          copy.landedWaits = false;
          actions.push({ kind: "landed_file", blobId });
        }
      }
    });
  }

  /** The entry checks of a blob that arrived have ended, whatever they
   * found: it no longer holds a place. When the member did not write it,
   * backfill's want of it is asked for again. */
  checked(blobId: Uint8Array, now: number): BlobRequestStep {
    return this.run(now, () => {
      const key = keyOf(blobId);
      const copy = this.copies.get(key);
      if (copy?.to === "member") {
        this.copies.delete(key);
        if (copy.landedWaits) {
          this.wantedBlob(blobId).landed = true;
        }
      }
    });
  }

  /** Backfill wrote a blob from its copy to a file: the copy no longer
   * holds a place, and the blob is announced as `written` does. */
  landedWritten(blobId: Uint8Array, now: number): BlobRequestStep {
    return this.run(now, (actions) => {
      this.endLandedCopy(blobId);
      this.announce(blobId, actions);
    });
  }

  /** Backfill dropped its copy of a blob without writing it. */
  landedDropped(blobId: Uint8Array, now: number): BlobRequestStep {
    return this.run(now, () => {
      this.endLandedCopy(blobId);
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
    for (const blob of outOfPeers(this.peers, this.wanted.values())) {
      blob.outOfPeers = true;
      actions.push({ kind: "out_of_peers", blobId: blob.id });
    }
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

  private wantedBlob(blobId: Uint8Array): WantedBlob {
    const key = keyOf(blobId);
    let blob = this.wanted.get(key);
    if (blob === undefined) {
      blob = {
        id: blobId,
        key,
        manifestOrder: Number.POSITIVE_INFINITY,
        wantedAt: this.nextWant++,
        live: false,
        landed: false,
        outOfPeers: false,
        refused: new Set(),
        spent: new Set(),
        open: new Map(),
      };
      this.wanted.set(key, blob);
    }
    return blob;
  }

  /** A blob neither the member nor backfill wants: its requests are
   * aborted and it is forgotten. */
  private forgetUnwanted(blob: WantedBlob, actions: BlobRequestAction[]) {
    if (blob.live || blob.landed) {
      return;
    }
    for (const request of blob.open.values()) {
      actions.push({ kind: "abort", request });
      this.forget(request);
    }
    this.wanted.delete(blob.key);
  }

  private endLandedCopy(blobId: Uint8Array): void {
    const key = keyOf(blobId);
    if (this.copies.get(key)?.to === "landed") {
      this.copies.delete(key);
    }
  }

  private announce(blobId: Uint8Array, actions: BlobRequestAction[]): void {
    const key = keyOf(blobId);
    for (const [peer, state] of this.peers) {
      if (state.connected && !state.remembered.has(key)) {
        actions.push({ kind: "announce", peer, blobIds: [blobId] });
      }
    }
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
    // A blob the member wants goes to the member, which writes it; backfill,
    // if it wants it too, is told once it is written.
    const copy: HandedCopy = blob.live
      ? { to: "member", landedWaits: blob.landed, written: false }
      : { to: "landed" };
    this.copies.set(blob.key, copy);
    actions.push({ kind: "deliver", request, to: copy.to });
  }

  private forget(request: number): OpenRequest {
    const open = this.requests.get(request)!;
    this.requests.delete(request);
    this.peer(open.peer).requests.delete(request);
    open.blob.open.delete(open.peer);
    return open;
  }

  private startRequests(actions: BlobRequestAction[], now: number): void {
    // Places taken: copies whose owner has not finished with them, and blobs
    // in flight at a peer that is not suspect. A blob in flight only at
    // suspects is not counted and may be asked again.
    let holding = this.copies.size;
    if (holding >= DA_HOLD_BACK_BLOBS) return;
    const waiting: WantedBlob[] = [];
    for (const blob of this.wanted.values()) {
      if (hasHealthyRequest(blob, this.peers)) {
        holding += 1;
        if (holding >= DA_HOLD_BACK_BLOBS) return;
      } else if (!this.copies.has(blob.key)) {
        waiting.push(blob);
      }
    }
    waiting.sort(
      (left, right) =>
        Number(right.live) - Number(left.live) ||
        left.manifestOrder - right.manifestOrder ||
        left.wantedAt - right.wantedAt,
    );
    for (const blob of waiting) {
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
        if (holding >= DA_HOLD_BACK_BLOBS) return;
      }
    }
  }

  /**
   * The peer to ask for a blob: connected, it never served wrong bytes for
   * it, it is not spent for it and it has a free place; for a blob the
   * member wants, it announced the blob. A blob already in flight, at
   * suspects, is asked again only of a peer that is not suspect, so never of
   * a peer it is open at. Among peers a blob only backfill wants may be
   * asked of, an announcement is no reason to prefer one.
   */
  private choosePeer(blob: WantedBlob): string | undefined {
    let best: Candidate | undefined;
    for (const [peer, state] of this.peers) {
      const first = blob.live ? state.remembered.get(blob.key) : 0;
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
