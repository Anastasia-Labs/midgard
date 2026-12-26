import { afterEach, describe, expect, it } from "vitest";

import { COMMITTEE_PINNED_TXS_TABLE } from "../src/l1/follower/queue-table.js";
import { COMMITTEE_RETENTION_PIN_FAILED } from "../src/l1/follower/retention-pins.js";
import {
  emulatorCommitteeConfig,
  emulatorFollower,
  emulatorWallet,
} from "./helpers/emulator-follower.js";

const closers: (() => Promise<void>)[] = [];
afterEach(async () => {
  for (const close of closers.splice(0).reverse()) await close();
});

const fixture = async () => {
  const wallet = await emulatorWallet();
  const config = await emulatorCommitteeConfig(wallet.account.seedPhrase);
  const follower = await emulatorFollower(config);
  closers.push(follower.close);
  const rows = async (sql: string, params: readonly (number | string)[]) =>
    follower.store.transaction("read", (tx) => tx.query(sql, params));
  return {
    follower,
    /** Whether the follower still stores a block at `slot`. */
    stored: async (slot: number) =>
      (await rows("SELECT 1 FROM l1_blocks WHERE slot = ?", [slot])).length > 0,
    pins: async () =>
      (await rows(`SELECT tx_hash FROM ${COMMITTEE_PINNED_TXS_TABLE}`, [])).map(
        (row) => Buffer.from(row.tx_hash as Uint8Array).toString("hex"),
      ),
  };
};

describe("retention pins for journalled availability intents", () => {
  it("keeps a hash from before submission until the journal releases it", async () => {
    const f = await fixture();
    const hash = "01".repeat(32);
    const retention = f.follower.retention;
    await retention.add(hash);
    await retention.sync();
    expect(await f.pins()).toEqual([hash]);
    retention.bind(() => [hash]);
    await f.follower.empty(f.follower.securityParameter + 3);
    expect(await f.pins()).toEqual([hash]);
    retention.bind(() => []);
    await f.follower.forward();
    expect(await f.pins()).toEqual([]);
  });

  it("remembers the journal snapshot written under the lock when it changed during sync", async () => {
    const f = await fixture();
    const before = "02".repeat(32);
    const during = "03".repeat(32);
    const retention = f.follower.retention;
    let reads = 0;
    // The journal changes while waiting for the cursor lock, then reverts.
    retention.bind(() => [++reads === 2 ? during : before]);
    await retention.sync();
    expect(await f.pins()).toEqual([during]);
    await retention.sync();
    expect(await f.pins()).toEqual([before]);
  });

  it("holds the prune back with a named reason while its pins cannot be written", async () => {
    const f = await fixture();
    const block = await f.follower.forward();
    const before = await f.follower.prunedThroughSlot();
    f.follower.retention.bind(() => {
      throw new Error("journal unavailable");
    });
    await f.follower.empty(f.follower.securityParameter + 3);
    expect(await f.follower.prunedThroughSlot()).toBe(before);
    expect(await f.stored(block.slot)).toBe(true);
    expect(f.follower.pruneErrors).toContain("journal unavailable");
    expect(f.follower.retention.reasons()).toEqual([
      `${COMMITTEE_RETENTION_PIN_FAILED}: journal unavailable`,
    ]);

    // Readable again: the pins are written, the prune resumes, the reason
    // clears.
    f.follower.retention.bind(() => []);
    await f.follower.forward();
    expect(await f.follower.prunedThroughSlot()).toBeGreaterThan(block.slot);
    expect(f.follower.retention.reasons()).toEqual([]);
  });
});
