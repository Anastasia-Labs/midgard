import {
  DA_BACKFILL_MAX_IN_FLIGHT,
  DA_READER_REQUEST_LIMIT_MS,
} from "@al-ft/midgard-core/da-blob";
import {
  type DaBlobHaveSender,
  type DaManifestResponse,
  type DaTimer,
  openDaBlobHaveSender,
  requestDaBlob,
  requestDaManifest,
  serveDaBlobById,
  serveDaBlobHave,
  serveDaManifestByHeader,
} from "@al-ft/midgard-da/blob-net";
import type { Connection, Libp2p } from "@libp2p/interface";

import type { DaPeerRegistry } from "../da/libp2p/DaPeerRegistry.js";
import {
  type BlobCopyOwner,
  BlobRequestRules,
  type BlobRequestStep,
} from "./blob-request-rules.js";

/** Milliseconds on a clock that never steps back, and a timer on it. */
export type MemberNetworkClock = {
  readonly now: () => number;
  readonly timer: DaTimer;
};

/** What the member's data plane needs from the member. */
export type MemberBlobOptions = {
  /** The ids a new connection is told of, oldest first: the blobs in
   * `pending/` and those of blocks not yet settled as landed. */
  readonly heldBlobIds: () => readonly Uint8Array[];
  /** A blob the member holds, or `undefined`. */
  readonly readBlob: (blobId: Buffer) => Promise<Uint8Array | undefined>;
  /** The encoded manifest the member holds for a header hash, or
   * `undefined`. */
  readonly readManifest: (
    headerHash: Buffer,
  ) => Promise<Uint8Array | undefined>;
  /** A whole copy of a wanted blob, matching its id. The member writes it
   * and calls `written`, then checks it and calls `checked`. */
  readonly onBlob: (blobId: Buffer, blob: Buffer) => void;
};

/** Where the blobs backfill wants for landed blocks go. */
export type LandedBlobHandlers = {
  /** A whole copy of a blob only backfill wants, matching its id. Backfill
   * writes it and calls `landedWritten`, or calls `landedDropped`. */
  readonly onBlob: (blobId: Buffer, blob: Buffer) => void;
  /** The member wrote a blob backfill wants to its file. */
  readonly onFile: (blobId: Buffer) => void;
  /** No connected peer is left to ask for a blob backfill wants, until
   * backfill says to try again. */
  readonly onOutOfPeers: (blobId: Buffer) => void;
  /** A blob request ended. Live requests have taken their places first. */
  readonly onRequestPlace: () => void;
};

/** How a `manifest-by-header` request ended. */
export type ManifestRequestResult =
  | DaManifestResponse
  | { readonly status: "error" };

/** The events the member and backfill report to the request rules, and
 * backfill's manifest requests. */
export type MemberBlobs = {
  /** An accepted offer or manifest names a blob the member does not hold.
   * `manifestOrder` places the earliest accepted manifest that names it,
   * lower first; leave it out while only offers name it. */
  want(blobId: Uint8Array, manifestOrder?: number): void;
  /** No accepted offer or manifest needs the blob any more. */
  unwant(blobId: Uint8Array): void;
  /** A blob from `onBlob` is written to its file. */
  written(blobId: Uint8Array): void;
  /** The entry checks of a blob from `onBlob` have ended. */
  checked(blobId: Uint8Array): void;
  /** Sets where the blobs backfill wants go, before its first
   * `wantLanded`. */
  receiveLanded(handlers: LandedBlobHandlers): void;
  /** Backfill wants a blob for a landed block. */
  wantLanded(blobId: Uint8Array): void;
  /** Backfill no longer wants the blob. */
  unwantLanded(blobId: Uint8Array): void;
  /** Peers that had no copy of a blob backfill wants may be asked again. */
  tryAgain(blobId: Uint8Array): void;
  /** A blob from the landed `onBlob` is written to its file. */
  landedWritten(blobId: Uint8Array): void;
  /** A blob from the landed `onBlob` is dropped unwritten. */
  landedDropped(blobId: Uint8Array): void;
  /** The peers connected now, in one fixed order. */
  connectedPeers(): readonly string[];
  /** Asks `peer` for the manifest of a header, in one of the peer's eight
   * request places; `undefined` when the peer is not connected or has no
   * free place or the manifest request limit is reached. */
  requestManifest(
    peer: string,
    headerHash: Uint8Array,
  ): Promise<ManifestRequestResult> | undefined;
};

/**
 * Serves `blob-have`, `blob-by-id` and `manifest-by-header` on every
 * connection. Requests to each peer use its newest open connection.
 * Only other members consume announcements. The producer only sends them.
 * Register before the node starts so every connection is covered.
 */
export const exchangeMemberBlobs = async (
  node: Libp2p,
  deploymentFingerprint: string,
  clock: MemberNetworkClock,
  options: MemberBlobOptions & { readonly registry: DaPeerRegistry },
): Promise<MemberBlobs & { stop(): void }> => {
  const rules = new BlobRequestRules();
  // The connection in use to each peer, for `blob-have` and requests.
  const current = new Map<string, Connection>();
  // Each connection keeps its `blob-have` sender for its life: the peer
  // resets a second `blob-have` stream on a connection, and a connection is
  // in use again when a newer one closes before it.
  const senders = new WeakMap<Connection, DaBlobHaveSender>();
  const requests = new Map<number, AbortController>();
  const manifestRequests = new Set<AbortController>();
  let landed: LandedBlobHandlers | undefined;
  let wake: { readonly at: number; readonly cancel: () => void } | undefined;
  let stopped = false;

  const start = (request: number, peer: string, blobId: Uint8Array) => {
    const controller = new AbortController();
    requests.set(request, controller);
    void requestDaBlob(
      current.get(peer)!,
      deploymentFingerprint,
      blobId,
      controller.signal,
    )
      .catch(() => ({ status: "error" as const }))
      .then((response) => {
        // An aborted request is over for the rules already.
        if (!requests.delete(request)) {
          return;
        }
        const step = rules.ended(request, response.status, clock.now());
        let owner: BlobCopyOwner | undefined;
        for (const action of step.actions) {
          if (action.kind === "deliver") {
            owner = action.to;
          }
        }
        apply(step);
        if (response.status === "found") {
          (owner === "landed" ? landed!.onBlob : options.onBlob)(
            Buffer.from(blobId),
            response.blob,
          );
        }
        landed?.onRequestPlace();
      });
  };

  // Backfill is told after every other action of a step is taken: what it
  // does in turn is a step of its own.
  const apply = (step: BlobRequestStep): void => {
    if (stopped) {
      return;
    }
    const tell: (() => void)[] = [];
    for (const action of step.actions) {
      if (action.kind === "start") {
        start(action.request, action.peer, action.blobId);
      } else if (action.kind === "abort") {
        requests.get(action.request)!.abort();
        requests.delete(action.request);
      } else if (action.kind === "announce") {
        senders.get(current.get(action.peer)!)?.announce(action.blobIds);
      } else if (action.kind === "landed_file") {
        tell.push(() => {
          landed!.onFile(Buffer.from(action.blobId));
        });
      } else if (action.kind === "out_of_peers") {
        tell.push(() => {
          landed!.onOutOfPeers(Buffer.from(action.blobId));
        });
      }
    }
    if (step.wakeAt !== wake?.at) {
      wake?.cancel();
      const at = step.wakeAt;
      wake =
        at === undefined
          ? undefined
          : {
              at,
              cancel: clock.timer(
                () => {
                  wake = undefined;
                  apply(rules.tick(clock.now()));
                },
                Math.max(0, at - clock.now()),
              ),
            };
    }
    for (const told of tell) {
      told();
    }
  };

  const adopt = (connection: Connection) => {
    const peer = connection.remotePeer.toString();
    current.set(peer, connection);
    const member =
      options.registry.getByPeerId(peer)?.signerIndex !== undefined;
    if (member && !senders.has(connection)) {
      senders.set(
        connection,
        openDaBlobHaveSender(connection, deploymentFingerprint),
      );
    }
    apply(
      rules.connected(peer, member ? options.heldBlobIds() : [], clock.now()),
    );
  };
  node.addEventListener("connection:open", ({ detail: connection }) => {
    if (stopped) {
      return;
    }
    // The newest connection to a peer is the one in use. The peer announces
    // on it again, and nothing it sends on it is handled before this event,
    // so what it announced before is forgotten here, and the requests open
    // on the older connection, which stays open, end as errors.
    const peer = connection.remotePeer.toString();
    if (current.delete(peer)) {
      apply(rules.disconnected(peer, clock.now()));
    }
    adopt(connection);
  });
  node.addEventListener("connection:close", ({ detail: connection }) => {
    const peer = connection.remotePeer.toString();
    if (stopped || current.get(peer) !== connection) {
      return;
    }
    current.delete(peer);
    apply(rules.disconnected(peer, clock.now()));
    // An older connection to the peer may still be open: it is in use again.
    const other = node
      .getConnections(connection.remotePeer)
      .find((open) => open.status === "open");
    if (other !== undefined) {
      adopt(other);
    }
  });

  await Promise.all([
    serveDaBlobHave(node, deploymentFingerprint, (peer, blobIds) => {
      apply(rules.announced(peer.toString(), blobIds, clock.now()));
    }),
    serveDaBlobById(node, deploymentFingerprint, options.readBlob),
    serveDaManifestByHeader(node, deploymentFingerprint, options.readManifest),
  ]);

  return {
    want: (blobId, manifestOrder) => {
      apply(rules.want(blobId, manifestOrder, clock.now()));
    },
    unwant: (blobId) => {
      apply(rules.unwant(blobId, clock.now()));
    },
    written: (blobId) => {
      apply(rules.written(blobId, clock.now()));
    },
    checked: (blobId) => {
      apply(rules.checked(blobId, clock.now()));
    },
    receiveLanded: (handlers) => {
      landed = handlers;
    },
    wantLanded: (blobId) => {
      apply(rules.wantLanded(blobId, clock.now()));
    },
    unwantLanded: (blobId) => {
      apply(rules.unwantLanded(blobId, clock.now()));
    },
    tryAgain: (blobId) => {
      apply(rules.tryAgain(blobId, clock.now()));
    },
    landedWritten: (blobId) => {
      apply(rules.landedWritten(blobId, clock.now()));
    },
    landedDropped: (blobId) => {
      apply(rules.landedDropped(blobId, clock.now()));
    },
    connectedPeers: () => [...current.keys()].sort(),
    requestManifest: (peer, headerHash) => {
      const open = current.get(peer);
      if (
        stopped ||
        open === undefined ||
        manifestRequests.size >= DA_BACKFILL_MAX_IN_FLIGHT ||
        !rules.takeManifestPlace(peer)
      ) {
        return undefined;
      }
      const controller = new AbortController();
      manifestRequests.add(controller);
      // A silent peer must eventually return its shared request place.
      const cancel = clock.timer(() => {
        controller.abort();
      }, DA_READER_REQUEST_LIMIT_MS);
      return requestDaManifest(
        open,
        deploymentFingerprint,
        headerHash,
        controller.signal,
      )
        .catch((): ManifestRequestResult => ({ status: "error" }))
        .then((result) => {
          cancel();
          manifestRequests.delete(controller);
          apply(rules.releaseManifestPlace(peer, clock.now()));
          return result;
        });
    },
    stop: () => {
      stopped = true;
      wake?.cancel();
      for (const controller of [...requests.values(), ...manifestRequests]) {
        controller.abort();
      }
      requests.clear();
      manifestRequests.clear();
    },
  };
};
