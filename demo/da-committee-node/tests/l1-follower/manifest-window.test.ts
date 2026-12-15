import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import type { FollowStatus } from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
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
import { simHeader } from "./queue-sim-traffic.js";

/** The encoded header of a block at `blockSlot`. */
const headerAt = (blockSlot: number): Uint8Array =>
  SDK.encodeHeaderCbor(
    simHeader(blockSlot, "00".repeat(28), 1_600_000_000_000 + blockSlot),
  );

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

const TIP = 50_000;
const BOUNDARY = 40_000;

describe("the manifest window", () => {
  it("holds headers up to the window past the tip, and not one slot more", () => {
    const window = new ManifestWindow({ slotLength: 1_000 });
    window.onStatus(status(TIP, BOUNDARY));
    // 960 000 ms of 1 000 ms slots.
    expect(window.inManifestWindow(headerAt(TIP + 960))).toBe(true);
    expect(window.inManifestWindow(headerAt(TIP + 961))).toBe(false);
    expect(window.inManifestWindow(headerAt(TIP))).toBe(true);
  });

  it("converts the window with the node's slot length", () => {
    const window = new ManifestWindow({ slotLength: 200 });
    window.onStatus(status(TIP, BOUNDARY));
    expect(window.inManifestWindow(headerAt(TIP + 4_800))).toBe(true);
    expect(window.inManifestWindow(headerAt(TIP + 4_801))).toBe(false);
  });

  it("refuses a header at or below the prune boundary", () => {
    const window = new ManifestWindow({ slotLength: 1_000 });
    window.onStatus(status(TIP, BOUNDARY));
    expect(window.inManifestWindow(headerAt(BOUNDARY))).toBe(false);
    expect(window.inManifestWindow(headerAt(BOUNDARY - 1))).toBe(false);
    expect(window.inManifestWindow(headerAt(BOUNDARY + 1))).toBe(true);
  });

  it("follows the latest status", () => {
    const window = new ManifestWindow({ slotLength: 1_000 });
    window.onStatus(status(TIP, BOUNDARY));
    window.onStatus(status(TIP + 10, BOUNDARY + 10));
    expect(window.inManifestWindow(headerAt(TIP + 970))).toBe(true);
    expect(window.inManifestWindow(headerAt(BOUNDARY + 10))).toBe(false);
    // A status without a tip or a boundary keeps the last ones.
    window.onStatus(status(null, null));
    expect(window.inManifestWindow(headerAt(TIP + 970))).toBe(true);
  });

  it("refuses everything until a status has carried the tip and the boundary", () => {
    const window = new ManifestWindow({ slotLength: 1_000 });
    expect(window.inManifestWindow(headerAt(TIP))).toBe(false);
    window.onStatus(status(TIP, null));
    expect(window.inManifestWindow(headerAt(TIP))).toBe(false);
    window.onStatus(status(null, BOUNDARY));
    expect(window.inManifestWindow(headerAt(TIP))).toBe(true);
  });

  it("refuses bytes that are not a header", () => {
    const window = new ManifestWindow({ slotLength: 1_000 });
    window.onStatus(status(TIP, BOUNDARY));
    expect(window.inManifestWindow(Buffer.from("not a header"))).toBe(false);
    expect(window.inManifestWindow(headerAt(TIP).subarray(1))).toBe(false);
  });

  it("refuses a slot length that is not positive", () => {
    expect(() => new ManifestWindow({ slotLength: 0 })).toThrow(
      "slot length must be positive",
    );
  });

  it("refuses a header at the boundary as the signing hold does", async () => {
    const store = new DaBlobStore(await blobRoot());
    const blocks = openHeldBlocks(await openHeldBlocksDatabase(), store);
    const window = new ManifestWindow({ slotLength: 1_000 });
    window.onStatus(status(Number(PRUNE_BOUNDARY), Number(PRUNE_BOUNDARY)));
    const verdicts: [string, boolean][] = [];
    for (const blockSlot of [PRUNE_BOUNDARY, PRUNE_BOUNDARY + 1n]) {
      const header = headerAt(Number(blockSlot));
      const blob = testBlob();
      await writePending(store, [blob]);
      const result = await blocks.hold(
        {
          ...testBlock([blob], SDK.decodeHeaderCbor(header).blockSlot),
          header: Buffer.from(header),
        },
        countingSigner().proof,
      );
      verdicts.push([result.kind, window.inManifestWindow(header)]);
    }
    expect(verdicts).toEqual([
      ["cannot_land", false],
      ["held", true],
    ]);
  });
});
