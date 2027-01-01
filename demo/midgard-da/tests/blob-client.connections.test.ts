import type { Libp2p, PeerId } from "@libp2p/interface";
import { type Multiaddr, multiaddr } from "@multiformats/multiaddr";
import { describe, expect, it, vi } from "vitest";

import {
  type DaBlobClientMember,
  keepDaFirstHopConnections,
} from "../src/blob-client.connections.js";
import { testClock } from "./helpers/test-clock.js";

/** A connection whose close rejects, as libp2p's does when the connection
 * is reset while it closes. */
const unclosable = () => ({
  status: "open",
  close: () => Promise.reject(new Error("reset EINVAL")),
  abort: vi.fn(),
  addEventListener: () => {},
});

const member = (signerIndex: number): DaBlobClientMember => ({
  id: {} as PeerId,
  addresses: [multiaddr(`/ip4/127.0.0.1/tcp/${(signerIndex + 1).toString()}`)],
  signerIndex,
});

describe("keepDaFirstHopConnections", () => {
  it("stops without failing when a close fails, aborting each connection it opened, and one whose dial ends after the stop", async () => {
    const first = member(0);
    const early = unclosable();
    const late = unclosable();
    let endLateDial: (connection: typeof late) => void = () => {};
    const node = {
      dial: (addresses: readonly Multiaddr[]) =>
        addresses[0] === first.addresses[0]
          ? Promise.resolve(early)
          : new Promise((resolve) => {
              endLateDial = resolve;
            }),
    } as unknown as Pick<Libp2p, "dial">;
    let connected: () => void = () => {};
    const firstConnected = new Promise<void>((resolve) => {
      connected = resolve;
    });

    const keeper = keepDaFirstHopConnections(
      node,
      [first, member(1)],
      2,
      (event) => {
        if (event.status === "connected") {
          connected();
        }
      },
      testClock().timer,
    );
    await firstConnected;
    await keeper.stop();
    expect(early.abort).toHaveBeenCalledOnce();

    const lateAborted = new Promise<void>((resolve) => {
      late.abort.mockImplementation(() => {
        resolve();
      });
    });
    endLateDial(late);
    await lateAborted;
    expect(late.abort).toHaveBeenCalledOnce();
  });
});
