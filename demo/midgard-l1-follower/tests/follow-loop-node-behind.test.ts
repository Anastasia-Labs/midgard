import type { ChainSyncEvent } from "@al-ft/l1-node-transport";
import { describe, expect, it } from "vitest";

import {
  type FactStore,
  FOLLOWER_NODE_BEHIND,
  type FollowStatus,
  openSqliteFactStore,
  slotTimeOnceRead,
} from "../src/index.js";
import {
  buildForkSteps,
  forkCorpus,
  simStoreOptions,
} from "../src/testing/index.js";
import { appliedAll, follow, script } from "./support/follow-loop.js";
import { FIXTURE_PROJECTION, SIM_K } from "./support/fork-sim.js";

/** A short fork scenario, as a lagging follower sees it: every tip is the final one. */
const corpusEntry = forkCorpus(SIM_K)[0]!;
const short = buildForkSteps(corpusEntry.scenario, [
  FIXTURE_PROJECTION,
]).steps.map((step) => step.event);
const lastTip = (events: readonly ChainSyncEvent[]) =>
  events[events.length - 1]!.tip;
const behind = (events: readonly ChainSyncEvent[]): ChainSyncEvent[] =>
  events.map((event) => ({ ...event, tip: lastTip(events) }));

const openStore = (): FactStore =>
  openSqliteFactStore({
    ...simStoreOptions([FIXTURE_PROJECTION], SIM_K, "sqlite"),
    path: ":memory:",
  });

describe("followChain: a node behind wall-clock time", () => {
  /** Slot time in ms: slot N starts at N seconds. */
  const slotConfig = { zeroTime: 0, zeroSlot: 0, slotLength: 1_000 };
  const slotTime = (slot: number) => slot * 1_000;
  const tip = lastTip(short).point;
  const tipSlot = tip.kind === "point" ? Number(tip.slot) : 0;
  const tipMs = slotTime(tipSlot);
  const behindReason = (status: FollowStatus) =>
    status.readiness.find((r) => r.reason === FOLLOWER_NODE_BEHIND);

  it("reports l1_node_behind past the bound, rechecks with no events, and clears on catch-up", async () => {
    const store = openStore();
    try {
      const s = script(behind(short));
      let now = tipMs + 301_000;
      let caughtUp = false;
      const { final, statuses } = await follow({
        store,
        script: s,
        nodeBehind: { slotTime, now: () => now, checkEveryMs: 5 },
        until: (status) => {
          if (!caughtUp && appliedAll(s)(status) && behindReason(status)) {
            // Every event is applied: only the timer can clear it now.
            caughtUp = true;
            now = tipMs + 299_000;
            return false;
          }
          return caughtUp && behindReason(status) === undefined;
        },
      });
      const lastBehind = statuses.filter(behindReason).at(-1)!;
      expect(lastBehind.nodeBehind).toEqual({
        tipSlot,
        lagMs: 301_000,
        boundMs: 300_000,
      });
      expect(behindReason(lastBehind)?.detail).toBe(
        `node tip slot ${tipSlot} is 301 s behind wall-clock time (bound 300 s)`,
      );
      // The loop kept following while behind: no exit, no wait, no stop
      // until the test aborted it.
      expect(
        statuses
          .filter((status) => status.state !== "stopped")
          .every((status) => ["starting", "following"].includes(status.state)),
      ).toBe(true);
      const cleared = statuses.at(-1)!;
      expect(cleared.events).toBe(short.length);
      expect(cleared.nodeBehind).toBeNull();
      expect(final.state).toBe("stopped");
    } finally {
      await store.close();
    }
  });

  it("never waits on a slot configuration it does not have: the lag is unknown and not ready, then judged as soon as the role has it", async () => {
    const store = openStore();
    try {
      const s = script(behind(short));
      // The role is still reading the slot configuration from the node.
      let answer!: (config: typeof slotConfig) => void;
      const read = new Promise<typeof slotConfig>((resolve) => {
        answer = resolve;
      });
      let answered = false;
      const { statuses } = await follow({
        store,
        script: s,
        nodeBehind: {
          slotTime: slotTimeOnceRead(() => read),
          now: () => tipMs + 299_000,
        },
        until: (status) => {
          if (!answered && appliedAll(s)(status) && behindReason(status)) {
            // Every event is applied and the timer is 10 s away: only the
            // answer can have it judged now.
            answered = true;
            answer(slotConfig);
            return false;
          }
          return answered && status.nodeBehind === null;
        },
      });
      // Every event was applied while the slot configuration was unknown.
      const unknown = statuses.filter(behindReason).at(-1)!;
      expect(unknown.events).toBe(short.length);
      expect(unknown.nodeBehind).toEqual({
        tipSlot,
        lagMs: null,
        boundMs: 300_000,
      });
      expect(behindReason(unknown)?.detail).toBe(
        `node tip slot ${tipSlot}: lag behind wall-clock time unknown, waiting on the node for the slot configuration (bound 300 s)`,
      );
      // Judged once it was known: within the bound.
      expect(behindReason(statuses.at(-1)!)).toBeUndefined();
    } finally {
      await store.close();
    }
  });

  it("skips the check when the slot configuration read fails: never judged, so not behind", async () => {
    const store = openStore();
    try {
      const s = script(behind(short));
      const { statuses, log } = await follow({
        store,
        script: s,
        nodeBehind: {
          slotTime: slotTimeOnceRead(() =>
            Promise.reject(new Error("era history unreadable")),
          ),
          now: () => tipMs + 301_000,
        },
        until: (status) => appliedAll(s)(status) && status.nodeBehind === null,
      });
      expect(statuses.at(-1)!.events).toBe(short.length);
      expect(behindReason(statuses.at(-1)!)).toBeUndefined();
      expect(log).toContain("node-behind check failed: era history unreadable");
    } finally {
      await store.close();
    }
  });

  it("lets the last judged result stand when the slot time throws", async () => {
    const store = openStore();
    try {
      const s = script(behind(short));
      let throws = 0;
      let failing = false;
      const { statuses, log } = await follow({
        store,
        script: s,
        nodeBehind: {
          slotTime: (slot) => {
            if (!failing) return slotTime(slot);
            throws += 1;
            throw new Error("clock unreadable");
          },
          now: () => tipMs + 301_000,
          checkEveryMs: 5,
        },
        until: (status) => {
          // Judged behind with every event applied: the timer's next
          // check is the one that throws.
          if (appliedAll(s)(status) && behindReason(status)) failing = true;
          return throws > 0;
        },
      });
      expect(statuses.at(-1)!.nodeBehind).toEqual({
        tipSlot,
        lagMs: 301_000,
        boundMs: 300_000,
      });
      expect(log).toContain("node-behind check failed: clock unreadable");
    } finally {
      await store.close();
    }
  });

  it("stays ready within the bound and without the option", async () => {
    for (const nodeBehind of [
      { slotTime, now: () => tipMs + 300_000 },
      undefined,
    ]) {
      const store = openStore();
      try {
        const s = script(behind(short));
        const { statuses } = await follow({
          store,
          script: s,
          ...(nodeBehind === undefined ? {} : { nodeBehind }),
          until: appliedAll(s),
        });
        expect(statuses.some(behindReason)).toBe(false);
        expect(statuses.every((status) => status.nodeBehind === null)).toBe(
          true,
        );
      } finally {
        await store.close();
      }
    }
  });
});

describe("slotTimeOnceRead", () => {
  const config = { zeroTime: 1_000, zeroSlot: 10, slotLength: 1_000 };
  const settled = () => new Promise((resolve) => setTimeout(resolve, 0));

  it("is unknown until the one read answers, then the slot's start", async () => {
    let reads = 0;
    let ended = 0;
    let answer!: (read: typeof config) => void;
    const slotTime = slotTimeOnceRead(
      () =>
        new Promise((resolve) => {
          reads += 1;
          answer = resolve;
        }),
    );
    const ask = () => slotTime(12, () => (ended += 1));
    expect(ask()).toBeUndefined();
    expect(ask()).toBeUndefined();
    expect(reads).toBe(1);
    answer(config);
    await settled();
    // The caller that started the read is told once.
    expect(ended).toBe(1);
    expect(ask()).toBe(3_000);
    expect(reads).toBe(1);
  });

  it("throws a failed read to the next call, once, then reads again", async () => {
    let reads = 0;
    let ended = 0;
    const slotTime = slotTimeOnceRead(() =>
      (reads += 1) === 1
        ? Promise.reject(new Error("era history unreadable"))
        : Promise.resolve(config),
    );
    const ask = () => slotTime(12, () => (ended += 1));
    expect(ask()).toBeUndefined();
    await settled();
    expect(ended).toBe(1);
    expect(ask).toThrow("era history unreadable");
    expect(ask()).toBeUndefined();
    await settled();
    expect(ask()).toBe(3_000);
    expect(reads).toBe(2);
  });
});
