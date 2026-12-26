// The deployment and topic ids the member-network tests share, a clock the
// test moves by hand, and waits on recorded events and libp2p events.
import {
  DaBlobGossipTopic,
  daBlobGossipTopicId,
} from "@al-ft/midgard-core/da-blob";
import { requestDaBlob } from "@al-ft/midgard-da/blob-net";
import type { GossipSub } from "@libp2p/gossipsub";
import type { Stream } from "@libp2p/interface";
import { peerIdFromString } from "@libp2p/peer-id";
import type { Libp2p } from "libp2p";

import type { MemberNetworkClock } from "../../src/net/member-network.js";

export const FINGERPRINT = "ab".repeat(28);

export const topic = (name: DaBlobGossipTopic): string =>
  daBlobGossipTopicId(FINGERPRINT, name);

// Every recorded event wakes every waiter, which checks its condition.
const waiters = new Set<() => void>();

/** Records that something happened: each `until` checks its condition. */
export const notify = () => {
  for (const waiter of [...waiters]) {
    waiter();
  }
};

/** Resolves once `check` holds; it is checked after each recorded event. */
export const until = (check: () => boolean): Promise<void> =>
  new Promise((resolve) => {
    const waiter = () => {
      if (check()) {
        waiters.delete(waiter);
        resolve();
      }
    };
    waiters.add(waiter);
    waiter();
  });

/** A clock that moves only when the test advances it. Timers due by then
 * fire in order, each at its own time. Setting a timer is an event. */
export const handClock = () => {
  let now = 0;
  const set: { at: number; fire: () => void; cancelled: boolean }[] = [];
  const clock: MemberNetworkClock = {
    now: () => now,
    timer: (callback, delayMs) => {
      const entry = { at: now + delayMs, fire: callback, cancelled: false };
      set.push(entry);
      notify();
      return () => {
        entry.cancelled = true;
      };
    },
  };
  return {
    clock,
    now: () => now,
    /** Delays of the timers not yet fired or cancelled. */
    pending: () =>
      set.filter((entry) => !entry.cancelled).map((entry) => entry.at - now),
    advance: (ms: number) => {
      const until = now + ms;
      for (;;) {
        const due = set
          .filter((entry) => !entry.cancelled && entry.at <= until)
          .sort((left, right) => left.at - right.at)[0];
        if (due === undefined) {
          break;
        }
        set.splice(set.indexOf(due), 1);
        now = due.at;
        due.fire();
      }
      now = until;
    },
  };
};

/** Resolves once `pubsub` knows `peer` is subscribed to `name`. */
export const untilSubscribed = (
  pubsub: GossipSub,
  name: DaBlobGossipTopic,
  peer: string,
): Promise<void> =>
  untilEvent(pubsub, "subscription-change", () =>
    pubsub.getSubscribers(topic(name)).some((id) => id.toString() === peer),
  );

/** Resolves once each of `peers` is in `pubsub`'s mesh for `name`. */
export const untilMeshed = (
  pubsub: GossipSub,
  name: DaBlobGossipTopic,
  peers: readonly string[],
): Promise<void> =>
  untilEvent(pubsub, "gossipsub:graft", () => {
    // The service is gossipsub's class, which reports its mesh; the type it
    // is exported as leaves that out.
    const mesh = (
      pubsub as GossipSub & { getMeshPeers(topic: string): string[] }
    ).getMeshPeers(topic(name));
    return peers.every((peer) => mesh.includes(peer));
  });

/** Resolves once `node` has `count` open connections to `peer`. */
export const untilConnections = (
  node: Libp2p,
  peer: string,
  count: number,
): Promise<void> =>
  new Promise((resolve) => {
    let settled = false;
    const listener = () => {
      const open = node
        .getConnections(peerIdFromString(peer))
        .filter((connection) => connection.status === "open").length;
      if (!settled && open === count) {
        settled = true;
        resolve();
      }
    };
    node.addEventListener("connection:open", listener);
    node.addEventListener("connection:close", listener);
    listener();
  });

/** Resolves once `stream` is no longer open. */
export const untilClosed = (stream: Stream): Promise<void> =>
  stream.status === "open"
    ? new Promise((resolve) => {
        stream.addEventListener(
          "close",
          () => {
            resolve();
          },
          { once: true },
        );
      })
    : Promise.resolve();

/**
 * Resolves once `member` answers a request `node` sends after everything it
 * sent the member before on their connection. The earlier bytes arrive
 * first, and the member handles them without waiting on anything, so it has
 * handled all of them.
 */
export const untilCaughtUp = async (
  node: Libp2p,
  member: string,
): Promise<void> => {
  const [connection] = node.getConnections(peerIdFromString(member));
  // No one holds the blob whose id is all zeros.
  const response = await requestDaBlob(
    connection,
    FINGERPRINT,
    Buffer.alloc(32),
    new AbortController().signal,
  );
  if (response.status !== "not_found") {
    throw new Error(`expected not_found, got ${response.status}`);
  }
};

const untilEvent = (
  pubsub: GossipSub,
  event: "subscription-change" | "gossipsub:graft",
  check: () => boolean,
): Promise<void> =>
  new Promise((resolve) => {
    // libp2p's event targets wrap each listener, so a settled waiter stays
    // registered and does nothing.
    let settled = false;
    const listener = () => {
      if (!settled && check()) {
        settled = true;
        resolve();
      }
    };
    pubsub.addEventListener(event, listener);
    listener();
  });
