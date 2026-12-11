import {
  type DaBlobHaveSender,
  type DaTimer,
  openDaBlobHaveSender,
  requestDaBlob,
  serveDaBlobById,
  serveDaBlobHave,
  serveDaManifestByHeader,
} from "@al-ft/midgard-da/blob-net";
import type { Connection, Libp2p } from "@libp2p/interface";

import {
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

/** The events the member reports to its request rules. */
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
};

/**
 * Serves `blob-have`, `blob-by-id` and `manifest-by-header` on every
 * connection. To each peer it announces, and makes the `blob-by-id` requests
 * the rules call for, on one connection: the newest open one. One timer, set
 * to when the rules next need the time, is the only one. Register before the
 * node starts, so that no connection opens without it.
 */
export const exchangeMemberBlobs = async (
  node: Libp2p,
  deploymentFingerprint: string,
  clock: MemberNetworkClock,
  options: MemberBlobOptions,
): Promise<MemberBlobs & { stop(): void }> => {
  const rules = new BlobRequestRules();
  // The connection in use to each peer, for `blob-have` and requests.
  const current = new Map<
    string,
    { readonly connection: Connection; readonly sender: DaBlobHaveSender }
  >();
  // Each connection keeps its `blob-have` sender for its life: the peer
  // resets a second `blob-have` stream on a connection, and a connection is
  // in use again when a newer one closes before it.
  const senders = new WeakMap<Connection, DaBlobHaveSender>();
  const requests = new Map<number, AbortController>();
  let wake: { readonly at: number; readonly cancel: () => void } | undefined;
  let stopped = false;

  const start = (request: number, peer: string, blobId: Uint8Array) => {
    const controller = new AbortController();
    requests.set(request, controller);
    void requestDaBlob(
      current.get(peer)!.connection,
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
        apply(rules.ended(request, response.status, clock.now()));
        if (response.status === "found") {
          options.onBlob(Buffer.from(blobId), response.blob);
        }
      });
  };

  const apply = (step: BlobRequestStep): void => {
    if (stopped) {
      return;
    }
    for (const action of step.actions) {
      if (action.kind === "start") {
        start(action.request, action.peer, action.blobId);
      } else if (action.kind === "abort") {
        requests.get(action.request)!.abort();
        requests.delete(action.request);
      } else {
        current.get(action.peer)!.sender.announce(action.blobIds);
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
  };

  const adopt = (connection: Connection) => {
    const peer = connection.remotePeer.toString();
    const sender =
      senders.get(connection) ??
      openDaBlobHaveSender(connection, deploymentFingerprint);
    senders.set(connection, sender);
    current.set(peer, { connection, sender });
    apply(rules.connected(peer, options.heldBlobIds(), clock.now()));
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
    if (stopped || current.get(peer)?.connection !== connection) {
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
    stop: () => {
      stopped = true;
      wake?.cancel();
      for (const controller of requests.values()) {
        controller.abort();
      }
      requests.clear();
    },
  };
};
