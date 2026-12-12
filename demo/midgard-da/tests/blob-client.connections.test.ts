import type { Libp2p, PeerId } from "@libp2p/interface";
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
  id: { toString: () => `member-${signerIndex}` } as unknown as PeerId,
  addresses: [],
  signerIndex,
});

describe("keepDaFirstHopConnections", () => {
  it("stops without failing when a close fails, aborting each connection it opened, and one whose dial ends after the stop", async () => {
    const early = unclosable();
    const late = unclosable();
    let endLateDial: (connection: typeof late) => void = () => {};
    const node = {
      peerStore: { merge: () => Promise.resolve() },
      dial: (id: PeerId) =>
        id.toString() === "member-0"
          ? Promise.resolve(early)
          : new Promise((resolve) => {
              endLateDial = resolve;
            }),
    } as unknown as Pick<Libp2p, "dial" | "peerStore">;
    let connected: () => void = () => {};
    const firstConnected = new Promise<void>((resolve) => {
      connected = resolve;
    });

    const keeper = keepDaFirstHopConnections(
      node,
      [member(0), member(1)],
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
