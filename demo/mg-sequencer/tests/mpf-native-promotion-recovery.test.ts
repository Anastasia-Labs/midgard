import { describe, expect, it, vi } from "vitest";

import type { PersistedNativeMpfReplay } from "../src/services/mpf-native-owner/protocol.js";
import { recoverNativeMpfJournals } from "../src/services/mpf-native-owner/recover-journal.js";

const hash = Buffer.alloc(32, 9);
const root = (n: number) => Buffer.alloc(32, n).toString("hex");
const submitted = { submittedTxHash: hash.toString("hex"), baseRoot: root(0) };
const journals = Array.from({ length: 20 }, (_, index) => ({
  header_hash: Buffer.alloc(28, index + 1),
  base_tail_header_hash: Buffer.alloc(28, index),
  intended_tx_hash: hash,
  append_index: index,
  nativeMpfReplay: {
    schema: 1 as const,
    ownerBinarySha256: Buffer.alloc(32, 5),
    baseRoot: Buffer.alloc(32, index),
    candidateRoot: Buffer.alloc(32, index + 1),
    eventLog: Buffer.alloc(92, index),
    eventLogDigest: Buffer.alloc(32, 6),
    eventRoots: Buffer.alloc(32, index + 1),
    eventCount: 1,
  },
}));
const [first, second] = journals;

const ownerAt = (index: number) => {
  let durable = root(index);
  const recover = vi.fn(async (replay: PersistedNativeMpfReplay) => {
    if (replay.candidateRoot === durable) return;
    expect(replay.baseRoot).toBe(durable);
    durable = replay.candidateRoot;
  });
  return { recover, currentDurableRoot: () => durable };
};

describe("Architecture G post-submit promotion recovery", () => {
  it("recovers the exact signed singleton after the owner epoch changes", async () => {
    const owner = ownerAt(0);
    await recoverNativeMpfJournals(owner, [first], submitted);
    expect(owner.recover).toHaveBeenCalledExactlyOnceWith({
      ...first.nativeMpfReplay,
      baseRoot: root(0),
      candidateRoot: root(1),
      ownerBinarySha256: root(5),
      eventLogDigest: root(6),
    });
  });

  it("resumes a signed append after interruption at every durable child including the tip", async () => {
    for (let index = 0; index <= journals.length; index++) {
      const owner = ownerAt(index);
      await expect(recoverNativeMpfJournals(owner, journals)).resolves.toBe(
        true,
      );
      expect(owner.currentDurableRoot()).toBe(root(journals.length));
      expect(
        owner.recover.mock.calls.map(([replay]) => replay.candidateRoot),
      ).toEqual(
        journals
          .map((_, i) => i + 1)
          .slice(Math.max(0, index - 1))
          .map(root),
      );
    }
  });

  it("binds the remaining suffix to the submitted transaction after its prefix landed", async () => {
    const owner = ownerAt(2);
    const live = journals.slice(2);
    await expect(
      recoverNativeMpfJournals(owner, live, {
        ...submitted,
        submittedTxHash: root(8),
      }),
    ).rejects.toThrow(/journal mismatch/);
    await recoverNativeMpfJournals(owner, live, submitted);
    expect(owner.currentDurableRoot()).toBe(root(journals.length));
    expect(owner.recover).toHaveBeenCalledTimes(live.length);
  });

  it("rejects a broken chain or missing replay before advancing the first child", async () => {
    const owner = ownerAt(0);
    for (const bad of [
      { ...second, append_index: 3 },
      { ...second, intended_tx_hash: null },
      { ...second, intended_tx_hash: Buffer.alloc(32, 7) },
      { ...second, base_tail_header_hash: Buffer.alloc(28, 7) },
      {
        ...second,
        nativeMpfReplay: {
          ...second.nativeMpfReplay,
          baseRoot: Buffer.alloc(32, 7),
        },
      },
      { ...second, nativeMpfReplay: undefined },
    ]) {
      await expect(
        recoverNativeMpfJournals(owner, [first, bad]),
      ).rejects.toThrow(/journal mismatch|missing native replay/);
    }
    await expect(
      recoverNativeMpfJournals(owner, journals, {
        ...submitted,
        baseRoot: root(7),
      }),
    ).rejects.toThrow(/journal mismatch/);
    await expect(
      recoverNativeMpfJournals(ownerAt(journals.length + 1), journals),
    ).rejects.toThrow(/durable root/);
    expect(owner.recover).not.toHaveBeenCalled();
  });

  it("ignores an absent or unsigned append only when no submitted generation is expected", async () => {
    const owner = ownerAt(0);
    for (const rows of [
      [],
      journals.map((row) => ({ ...row, intended_tx_hash: null })),
    ]) {
      await expect(recoverNativeMpfJournals(owner, rows)).resolves.toBe(false);
      await expect(
        recoverNativeMpfJournals(owner, rows, submitted),
      ).rejects.toThrow(/journal mismatch/);
    }
    expect(owner.recover).not.toHaveBeenCalled();
  });
});
