import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import type { FollowStatus } from "@al-ft/midgard-l1-follower";
import { describe, expect, it } from "vitest";

import { ManifestWindow } from "../../src/l1/manifest-window.js";
import {
  blobRoot,
  countingSigner,
  openHeldBlocks,
  openHeldBlocksDatabase,
  PRUNE_BOUNDARY,
  testBlob,
  testBlock,
  writePending,
} from "../helpers/held-blocks.js";

const timeAt = (slot: number, length = 1000) => BigInt((slot + 1) * length - 1);

const status = (
  tipSlot: number | null,
  prunedThroughSlot: number | null,
): Pick<FollowStatus, "tip" | "prune"> => ({
  tip: tipSlot === null ? null : { slot: tipSlot, height: 1 },
  prune: {
    steps: 1,
    prunedThroughSlot,
    lastError: null,
    failures: 0,
    floorLags: [],
  },
});

const inWindow = (window: ManifestWindow, time: bigint) =>
  window.manifestSlot(time) !== undefined;
const TIP = 50_000;
const BOUNDARY = 40_000;

describe("the manifest window", () => {
  it("holds headers up to the window past the tip, and not one slot more", () => {
    const window = new ManifestWindow({
      zeroSlot: 0,
      zeroTime: 0,
      slotLength: 1_000,
    });
    window.onStatus(status(TIP, BOUNDARY));
    // 960 000 ms of 1 000 ms slots.
    expect(inWindow(window, timeAt(TIP + 960))).toBe(true);
    expect(inWindow(window, timeAt(TIP + 961))).toBe(false);
    expect(inWindow(window, timeAt(TIP))).toBe(true);
  });

  it("converts the window with the node's slot length", () => {
    const window = new ManifestWindow({
      zeroSlot: 0,
      zeroTime: 0,
      slotLength: 200,
    });
    window.onStatus(status(TIP, BOUNDARY));
    expect(inWindow(window, timeAt(TIP + 4_800, 200))).toBe(true);
    expect(inWindow(window, timeAt(TIP + 4_801, 200))).toBe(false);
  });

  it("refuses a header at or below the prune boundary", () => {
    const window = new ManifestWindow({
      zeroSlot: 0,
      zeroTime: 0,
      slotLength: 1_000,
    });
    window.onStatus(status(TIP, BOUNDARY));
    expect(inWindow(window, timeAt(BOUNDARY))).toBe(false);
    expect(inWindow(window, timeAt(BOUNDARY - 1))).toBe(false);
    expect(inWindow(window, timeAt(BOUNDARY + 1))).toBe(true);
  });

  it("follows the latest status", () => {
    const window = new ManifestWindow({
      zeroSlot: 0,
      zeroTime: 0,
      slotLength: 1_000,
    });
    window.onStatus(status(TIP, BOUNDARY));
    window.onStatus(status(TIP + 10, BOUNDARY + 10));
    expect(inWindow(window, timeAt(TIP + 970))).toBe(true);
    expect(inWindow(window, timeAt(BOUNDARY + 10))).toBe(false);
    // A status without a tip or a boundary keeps the last ones.
    window.onStatus(status(null, null));
    expect(inWindow(window, timeAt(TIP + 970))).toBe(true);
  });

  it("refuses everything until a status has carried the tip and the boundary", () => {
    const window = new ManifestWindow({
      zeroSlot: 0,
      zeroTime: 0,
      slotLength: 1_000,
    });
    expect(inWindow(window, timeAt(TIP))).toBe(false);
    window.onStatus(status(TIP, null));
    expect(inWindow(window, timeAt(TIP))).toBe(false);
    window.onStatus(status(null, BOUNDARY));
    expect(inWindow(window, timeAt(TIP))).toBe(true);
  });

  it("refuses a slot length that is not positive", () => {
    expect(
      () => new ManifestWindow({ zeroSlot: 0, zeroTime: 0, slotLength: 0 }),
    ).toThrow("slot length must be positive");
  });

  it("refuses a header at the boundary as the signing hold does", async () => {
    const store = new DaBlobStore(await blobRoot());
    const blocks = openHeldBlocks(await openHeldBlocksDatabase(), store);
    const window = new ManifestWindow({
      zeroSlot: 0,
      zeroTime: 0,
      slotLength: 1_000,
    });
    window.onStatus(status(Number(PRUNE_BOUNDARY), Number(PRUNE_BOUNDARY)));
    const verdicts: [string, boolean][] = [];
    for (const blockSlot of [PRUNE_BOUNDARY, PRUNE_BOUNDARY + 1n]) {
      const time = timeAt(Number(blockSlot));
      const blob = testBlob();
      await writePending(store, [blob]);
      const result = await blocks.hold(
        testBlock([blob], blockSlot),
        countingSigner().proof,
      );
      verdicts.push([result.kind, inWindow(window, time)]);
    }
    expect(verdicts).toEqual([
      ["cannot_land", false],
      ["held", true],
    ]);
  });
});
