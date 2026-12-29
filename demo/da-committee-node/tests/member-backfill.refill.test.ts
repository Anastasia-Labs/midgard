import { setImmediate } from "node:timers/promises";

import {
  DA_BACKFILL_MAX_IN_FLIGHT,
  daBlobId,
} from "@al-ft/midgard-core/da-blob";
import { buildDaCommitmentV1 } from "@al-ft/midgard-core/da-commitment";
import { encodeDaBlockManifest } from "@al-ft/midgard-core/da-messages";
import { describe, expect, it, vi } from "vitest";

import { Backfill, type BackfillOptions } from "../src/member/backfill.js";
import { randomLandingBlock } from "./helpers/backfill-members.js";
import { COMMITMENT } from "./helpers/committee-members.js";
import { refsOf } from "./helpers/data-peers.js";
import { FINGERPRINT } from "./helpers/member-network-waits.js";
import { hex } from "./helpers/member-networks.js";

// Stop the member between block steps. A real commitment is built and
// checked on each step, but no disk or network timing decides the order.
const recovery = (missing = 1) => {
  const blocks = new Map(
    Array.from({ length: DA_BACKFILL_MAX_IN_FLIGHT + 2 }, (_, i) => {
      const block = randomLandingBlock(i + 1);
      return [hex(block.headerHash), block] as const;
    }),
  );
  const headers = [...blocks.keys()];
  const unavailable = new Set(headers.slice(0, missing));
  const files = new Map(
    [...blocks.values()].flatMap(({ blobs }) =>
      blobs.map((blob) => [hex(daBlobId(blob)), blob] as const),
    ),
  );
  const turns: Parameters<BackfillOptions["member"]["runBlockStep"]>[0][] = [];
  const asked: string[] = [];
  let full = false;
  let onRequestPlace: () => void;
  const backfill = new Backfill({
    commitment: COMMITMENT,
    member: {
      isNamed: () => false,
      runBlockStep: (step) => {
        turns.push(step);
      },
    },
    landing: {
      oldestWanted: (count) =>
        [...blocks.keys()]
          .slice(0, count)
          .map((headerHash, createdSlot) => ({ headerHash, createdSlot })),
      removeWanted: (key) => {
        blocks.delete(key);
      },
      queueRow: async (key) => ({
        kind: "unspent",
        createdSlot: 1,
        daCommitment: Buffer.from(blocks.get(key)!.daCommitment, "hex"),
        final: true,
      }),
    },
    held: {
      lookup: async () => undefined,
      hold: async () => ({ kind: "held", signature: null }),
      delete: vi.fn(),
      deleteUnheld: async () => [],
    },
    blobs: {
      read: async (id) => files.get(hex(id)),
      writePending: vi.fn(),
    },
    network: {
      connectedPeers: () => ["peer"],
      requestManifest: (_peer, id) => {
        if (full) return undefined;
        const key = hex(id);
        asked.push(key);
        if (unavailable.has(key))
          return Promise.resolve({ status: "not_found" });
        const block = blocks.get(key)!;
        const manifest = {
          deploymentFingerprint: Buffer.from(FINGERPRINT, "hex"),
          header: block.headerBytes,
          blobs: refsOf(block.blobs),
        };
        return Promise.resolve({
          status: "found",
          manifest,
          bytes: encodeDaBlockManifest(manifest),
        });
      },
      receiveLanded: (handlers) => {
        onRequestPlace = handlers.onRequestPlace;
      },
      wantLanded: vi.fn(),
      unwantLanded: vi.fn(),
      tryAgain: vi.fn(),
      landedDropped: vi.fn(),
      landedWritten: vi.fn(),
    },
  });
  const holdNext = async () => {
    await turns.shift()!({
      commitment: async (input) => buildDaCommitmentV1(input),
    });
    await setImmediate();
  };
  return {
    backfill,
    headers,
    unavailable,
    blocks,
    asked,
    turns,
    holdNext,
    setFull: (value: boolean) => {
      full = value;
    },
    blobFinished: () => onRequestPlace(),
  };
};

describe("backfill between polls", () => {
  it("replaces each successful hold without exceeding the window or retrying failures", async () => {
    const { backfill, headers, asked, holdNext } = recovery();
    await backfill.step();
    await setImmediate();
    expect(asked).toEqual(headers.slice(0, DA_BACKFILL_MAX_IN_FLIGHT));
    await holdNext();
    expect(asked).toEqual(headers.slice(0, DA_BACKFILL_MAX_IN_FLIGHT + 1));
    await holdNext();
    expect(asked).toEqual(headers);
    await backfill.step();
    expect(asked).toEqual([...headers, headers[0]]);
    await backfill.stop();
  });

  it("gets past a full window of unavailable headers and retries them on later polls", async () => {
    const { backfill, headers, asked, unavailable, blocks, holdNext } =
      recovery(DA_BACKFILL_MAX_IN_FLIGHT);
    await backfill.step();
    await setImmediate();
    expect(asked).toEqual([...unavailable]);

    await backfill.step();
    await setImmediate();
    const next = headers[DA_BACKFILL_MAX_IN_FLIGHT]!;
    expect(asked).toContain(next);
    await holdNext();
    expect(blocks.has(next)).toBe(false);

    unavailable.clear();
    await backfill.step();
    await setImmediate();
    const remaining = blocks.size;
    for (let i = 0; i < remaining; i += 1) await holdNext();
    expect(blocks.size).toBe(0);
    await backfill.stop();
  });

  it("leaves the member free to sign between successive recovery holds", async () => {
    const { backfill, turns, holdNext } = recovery();
    await backfill.step();
    await setImmediate();
    expect(turns).toHaveLength(1);
    let signed = false;
    turns.push(async () => {
      signed = true;
    });
    await holdNext();
    await holdNext();
    expect(signed).toBe(true);
    expect(turns).toHaveLength(1);
    await backfill.stop();
  });

  it("wakes the unsent manifests when live traffic frees a peer place", async () => {
    const { backfill, headers, asked, setFull, blobFinished } = recovery();
    setFull(true);
    await backfill.step();
    await backfill.step();
    expect(asked).toEqual([]);
    setFull(false);
    blobFinished();
    expect(asked).toEqual(headers.slice(0, DA_BACKFILL_MAX_IN_FLIGHT));
    await backfill.stop();
  });

  it("gives the first free peer place to the oldest unsent request", async () => {
    const { backfill, headers, asked, holdNext, setFull } = recovery();
    await backfill.step();
    await setImmediate();
    setFull(true);
    await holdNext();
    expect(asked).toEqual(headers.slice(0, DA_BACKFILL_MAX_IN_FLIGHT));
    setFull(false);
    await holdNext();
    expect(asked).toEqual(headers);
    await backfill.stop();
  });
});
