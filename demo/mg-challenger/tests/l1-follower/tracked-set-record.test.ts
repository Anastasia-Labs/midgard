import { SIM_ORIGIN } from "@al-ft/midgard-l1-follower/testing";
import { openWatcherFollowerRuntime } from "@al-ft/midgard-replica/l1-follower";
import { getAddressDetails } from "@lucid-evolution/lucid";
import { afterEach, describe, expect, it } from "vitest";

import { watcherFollowerStarted } from "../../src/runtime/watcher-runtime.decision-driver.js";
import { SIM_HUB_ORACLE_ONE_SHOT } from "../support/l1-follower-state-queue-traffic.js";
import {
  chainEvents,
  D,
  RECOVERY_DEPTH,
  scriptedTransport,
  until,
  WALLET,
} from "../support/l1-follower-store-reset.js";

const opened: (() => Promise<void>)[] = [];
afterEach(async () => {
  for (const close of opened.splice(0).reverse()) await close();
});

describe("the watcher's tracked-set record", () => {
  it("holds none of the watcher's wallets: they are seeded, not tracked", async () => {
    const events = chainEvents(2);
    const wallet = WALLET;
    const details = getAddressDetails(wallet);
    const follower = openWatcherFollowerRuntime({
      deployment: D,
      storePath: ":memory:",
      automaticRecoveryMaxDepth: RECOVERY_DEPTH,
      origin: {
        origin: SIM_ORIGIN.point,
        hubOracleOneShot: SIM_HUB_ORACLE_ONE_SHOT,
      },
      node: {
        binaryPath: "unused",
        socketPath: "unused",
        networkMagic: 42,
        requestTimeoutMs: 1_000,
      },
      walletAddresses: [wallet],
      unsafeTransportForTest: scriptedTransport(events, { acked: 0 }),
    });
    opened.push(() => follower.close());
    await until("the follower's start", () =>
      watcherFollowerStarted(follower.status()),
    );
    const record = await follower.store.trackedSetRecord();
    if (record === null) throw new Error("no tracked-set record");
    // The record holds the protocol set (not vacuous) and no wallet item.
    expect(record.trackedSet.policies.length).toBeGreaterThan(0);
    expect(record.trackedSet.addresses).not.toContain(
      details.address.hex.toLowerCase(),
    );
    expect(record.trackedSet.paymentCredentials).not.toContain(
      details.paymentCredential?.hash.toLowerCase(),
    );
  });
});
