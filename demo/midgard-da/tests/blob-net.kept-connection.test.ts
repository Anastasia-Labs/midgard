import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  deferred,
  libp2pNodes,
} from "@al-ft/midgard-test-support/libp2p-nodes";
import type { Connection, Libp2p } from "@libp2p/interface";
import { describe, expect, it } from "vitest";

import { daRedialDelayMs, keepDaConnection } from "../src/blob-net.js";
import { eventLog, handTimer } from "./helpers/kept-connection.js";

const startNode = libp2pNodes(DA_TRANSPORT_LIMITS);

describe("daRedialDelayMs", () => {
  it("waits 1, 2, 4 and 8 seconds, then 8 seconds for ever", () => {
    expect([0, 1, 2, 3, 4, 5, 100].map(daRedialDelayMs)).toEqual([
      1_000, 2_000, 4_000, 8_000, 8_000, 8_000, 8_000,
    ]);
  });
});

describe("keepDaConnection", () => {
  it("redials a dropped connection on the schedule while dials fail, then restarts the schedule", async () => {
    // The dialing node denies its own dials: refused by the peer, they would
    // count against the peer's five inbound connections a second from one
    // host, and the dial let through would be refused as well.
    let dialsDenied = false;
    const peer = await startNode();
    const node = await startNode({
      connectionGater: { denyDialPeer: () => dialsDenied },
    });
    const timers = handTimer();
    const log = eventLog();
    // A dial can resolve before the peer's side of the connection is up, and
    // the peer hangs up only connections it has.
    const peerOpens = () =>
      new Promise((resolve) => {
        peer.addEventListener("connection:open", resolve, { once: true });
      });

    const firstOpen = peerOpens();
    const kept = keepDaConnection(
      node,
      peer.getMultiaddrs(),
      log.onChange,
      timers.timer,
    );
    await Promise.all([log.until(1), firstOpen]);
    expect(log.events).toEqual(["connected"]);
    expect(timers.set).toHaveLength(0);

    dialsDenied = true;
    await peer.hangUp(node.peerId);
    await log.until(2);
    const expected = [1_000, 2_000, 4_000, 8_000, 8_000, 8_000];
    for (const [index, delayMs] of expected.entries()) {
      const timer = await timers.nth(index + 1);
      expect(timer.delayMs).toBe(delayMs);
      timer.fire();
    }
    // A timer is set only once the dial before it has failed, so no dial is
    // in flight when dials are let through.
    const last = await timers.nth(expected.length + 1);
    expect(last.delayMs).toBe(8_000);

    dialsDenied = false;
    const reopen = peerOpens();
    last.fire();
    await Promise.all([log.until(3), reopen]);
    expect(log.events).toEqual(["connected", "disconnected", "connected"]);

    await peer.hangUp(node.peerId);
    await log.until(4);
    const afterReconnect = await timers.nth(expected.length + 2);
    expect(afterReconnect.delayMs).toBe(1_000);

    kept.stop();
    expect(afterReconnect.cancelled).toBe(true);
    expect(timers.set).toHaveLength(expected.length + 2);
    expect(log.events).toEqual([
      "connected",
      "disconnected",
      "connected",
      "disconnected",
    ]);
  });

  it("dials a peer whose addresses the node's peer store has expired", async () => {
    // libp2p forgets an address an hour after it first saw it, and adding the
    // address again does not renew it. Here it forgets at once.
    const [peer, node] = await Promise.all([
      startNode(),
      startNode({ peerStore: { maxAddressAge: 0 } }),
    ]);
    const log = eventLog();

    const kept = keepDaConnection(
      node,
      peer.getMultiaddrs(),
      log.onChange,
      handTimer().timer,
    );
    await log.until(1);
    expect(log.events).toEqual(["connected"]);
    kept.stop();
  });

  it("counts a failed first dial as a drop and stops cleanly while waiting", async () => {
    const peer = await startNode();
    const addresses = peer.getMultiaddrs();
    await peer.stop();
    const node = await startNode();
    const timers = handTimer();
    const log = eventLog();

    const kept = keepDaConnection(node, addresses, log.onChange, timers.timer);
    const first = await timers.nth(1);
    expect(first.delayMs).toBe(1_000);

    kept.stop();
    expect(first.cancelled).toBe(true);
    expect(log.events).toEqual([]);
  });

  it("counts a dial that returns a closed connection as a failed dial", async () => {
    const [peer, node] = await Promise.all([startNode(), startNode()]);
    const timers = handTimer();
    const log = eventLog();
    const closing: Pick<Libp2p, "dial"> = {
      dial: async (target, options) => {
        const opened = await node.dial(target, options);
        await opened.close();
        return opened;
      },
    };

    const kept = keepDaConnection(
      closing,
      peer.getMultiaddrs(),
      log.onChange,
      timers.timer,
    );
    const first = await timers.nth(1);
    expect(first.delayMs).toBe(1_000);
    expect(log.events).toEqual([]);
    kept.stop();
  });

  it("leaves its connection open when stopped, and does nothing when it drops later", async () => {
    const [peer, node] = await Promise.all([startNode(), startNode()]);
    const timers = handTimer();
    const log = eventLog();
    const kept = keepDaConnection(
      node,
      peer.getMultiaddrs(),
      log.onChange,
      timers.timer,
    );
    await log.until(1);

    kept.stop();
    const [connection] = log.connections;
    expect(connection.status).toBe("open");
    const closed = new Promise((resolve) => {
      connection.addEventListener("close", resolve, { once: true });
    });
    await peer.stop();
    await closed;

    expect(log.events).toEqual(["connected"]);
    expect(timers.set).toHaveLength(0);
  });

  it.each([
    ["aborts it", true, "AbortError"],
    ["ignores the connection it still opens", false, "open"],
  ])(
    "stopped during a dial, %s and reports nothing",
    async (_, passSignal, outcome) => {
      const [peer, node] = await Promise.all([startNode(), startNode()]);
      const timers = handTimer();
      const log = eventLog();
      const dialed = deferred<{ opened: Promise<Connection> }>();
      const dialing: Pick<Libp2p, "dial"> = {
        dial: (target, options) => {
          const opened = node.dial(target, passSignal ? options : {});
          dialed.resolve({ opened });
          return opened;
        },
      };

      keepDaConnection(
        dialing,
        peer.getMultiaddrs(),
        log.onChange,
        timers.timer,
      ).stop();
      const { opened } = await dialed.promise;

      expect(
        await opened.then(
          (connection) => connection.status,
          (error: unknown) => (error as Error).name,
        ),
      ).toBe(outcome);
      expect(log.events).toEqual([]);
      expect(timers.set).toHaveLength(0);
    },
  );
});
