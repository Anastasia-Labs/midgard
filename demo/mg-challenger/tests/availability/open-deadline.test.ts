import { MAX_COMMIT_BLOCKS } from "@al-ft/midgard-core/da-blob";
import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it, vi } from "vitest";

import { fixture, utxo } from "../support/availability-challenge-fixture.js";
import {
  actions,
  ADA,
  answered,
  io,
  liveChallenge,
  observation,
  OPENING,
  openLanded,
  runtime,
  TIMEOUT_COLLATERAL,
  withheld,
} from "./concurrent-challenges.fixture.js";

describe("Open deadline through actual watcher reconciliation", () => {
  it("leaves an attestation past Open to the classifier without probing DA or opening late", async () => {
    const window = SELECTED_DEPLOYMENT_PROFILE.timing.da_challenge_window_ms;
    const { attested } = fixture("5d", BigInt(Date.now() - window - 1));
    const state = observation([attested]);
    const watcher = await runtime();
    try {
      await watcher.reconcile(state, true);
      expect(await watcher.pendingAvailabilityHeaders(state)).toEqual(
        new Map([[attested.headerHash, "open_expired"]]),
      );
      expect(io.publicPayload).not.toHaveBeenCalled();
      expect(io.snapshot).not.toHaveBeenCalled();
      expect(io.run).not.toHaveBeenCalled();
    } finally {
      await watcher.close();
    }
  });

  it("still closes a live challenge when commitment discovery consumes another header's Open cutoff", async () => {
    vi.useFakeTimers({
      toFake: ["Date", "performance", "setTimeout", "clearTimeout"],
    });
    const now = 1_800_000_000_000;
    vi.setSystemTime(now);
    const window = BigInt(
      SELECTED_DEPLOYMENT_PROFILE.timing.da_challenge_window_ms,
    );
    const withheld = fixture("59", BigInt(now) - window + 100n);
    const complete = liveChallenge("5a");
    openLanded(complete.challenged.headerHash);
    io.utxos = [utxo(0, TIMEOUT_COLLATERAL, "f1"), utxo(1, 10n * ADA, "f2")];
    io.attestedCommitment.mockImplementation(async () => {
      await vi.advanceTimersByTimeAsync(100);
      return withheld.commitment;
    });
    const watcher = await runtime();
    try {
      await watcher.reconcile(
        observation([withheld.attested, answered(complete.challenged)]),
        true,
      );
      expect(io.attestedCommitment).toHaveBeenCalledTimes(1);
      expect(io.sourceSignals[0]!.reason).toBeInstanceOf(
        SDKDa.DaAvailabilityReadScopeExpiredError,
      );
      expect(watcher.status()).toMatchObject({
        action: "close",
        missedOpenDeadlines: [withheld.attested.headerHash],
      });
      expect(actions()).toEqual([[complete.challenged.headerHash, "close"]]);
      expect(io.opens).toEqual([]);
    } finally {
      await watcher.close();
      vi.useRealTimers();
    }
  });

  it("aborts all active source scopes on rollback and rejects the late commitment before a fresh Open attempt", async () => {
    const withheldHeader = withheld("5b");
    let began!: () => void;
    const started = new Promise<void>((resolve) => {
      began = resolve;
    });
    let finish!: (commitment: SDKDa.DaAvailabilityCommitment) => void;
    io.attestedCommitment.mockImplementationOnce(async () => {
      began();
      return await new Promise<SDKDa.DaAvailabilityCommitment>((resolve) => {
        finish = resolve;
      });
    });
    io.utxos = [
      utxo(0, TIMEOUT_COLLATERAL, "f1"),
      utxo(1, OPENING, "f2"),
      utxo(2, 100n * ADA, "f2"),
    ];
    const watcher = await runtime();
    try {
      const state = observation([withheldHeader.attested]);
      const pending = watcher.reconcile(state, true);
      await started;
      const previousSignals = [...io.sourceSignals];
      watcher.invalidateForRollback();
      expect(previousSignals.length).toBeGreaterThan(0);
      expect(previousSignals.every((signal) => signal.aborted)).toBe(true);
      await pending;
      expect(io.run).not.toHaveBeenCalled();
      finish(withheldHeader.commitment);
      await new Promise<void>((resolve) => setImmediate(resolve));
      await watcher.reconcile(state, true);
      expect(actions()).toEqual([[withheldHeader.attested.headerHash, "open"]]);
    } finally {
      finish(withheldHeader.commitment);
      await watcher.close();
    }
  });

  it("passes the authenticated absolute cutoff and the discovery scope to funding preparation", async () => {
    const withheldHeader = withheld("5c");
    const halfOpen = OPENING / 2n + 50n * ADA;
    io.utxos = [
      utxo(0, TIMEOUT_COLLATERAL, "f1"),
      utxo(1, halfOpen, "f2"),
      utxo(2, halfOpen + 100n * ADA, "f2"),
    ];
    const watcher = await runtime();
    try {
      await watcher.reconcile(observation([withheldHeader.attested]), true);
      const operation: Pick<
        Parameters<typeof SDKDa.runDaAvailabilityOperation>[1],
        "action" | "unsignedDeadlineMs" | "preparationScope"
      > = io.run.mock.calls[0]![1];
      const node = Data.castFrom(
        withheldHeader.attested.queue!.datum.data,
        SDK.StateQueueNode,
      );
      const cutoff =
        Number(node.header.endTime) +
        SELECTED_DEPLOYMENT_PROFILE.timing.da_challenge_window_ms;
      expect(operation).toMatchObject({
        action: "prepare",
        unsignedDeadlineMs: expect.any(Number),
        preparationScope: { deadlineEpochMs: expect.any(Number) },
      });
      expect(io.lucidInstances).toHaveLength(2);
      expect(io.lucidInstances[1]).not.toBe(io.lucidInstances[0]);
      const scope = operation.preparationScope;
      if (scope === undefined)
        throw new Error("Watcher omitted shared preparation scope");
      expect(scope.deadlineEpochMs).toBe(operation.unsignedDeadlineMs);
      expect(operation.unsignedDeadlineMs).toBe(cutoff);
      expect(scope.signal.aborted).toBe(true);
      // Once the consolidating prepare produces an exact coin, the next tick Opens directly.
      io.utxos = [
        utxo(0, TIMEOUT_COLLATERAL, "f1"),
        utxo(0, OPENING, "f3"),
        utxo(1, 100n * ADA, "f3"),
      ];
      await watcher.reconcile(observation([withheldHeader.attested]), true);
      expect(actions()).toEqual([
        [withheldHeader.attested.headerHash, "prepare"],
        [withheldHeader.attested.headerHash, "open"],
      ]);
    } finally {
      await watcher.close();
    }
  });
});

it("drains cold attestations and a new append independently, then rotates fresh public reads", async () => {
  const n = MAX_COMMIT_BLOCKS;
  const all = Array.from({ length: 6 * n }, (_, index) =>
    fixture((0x60 + index).toString(16), BigInt(Date.now())),
  );
  const entries = all.map(({ attested }) => attested);
  const hashes = entries.map(({ headerHash }) => headerHash);
  io.attestedCommitment.mockImplementation(
    async (_, hash) => all[hashes.indexOf(hash)]!.commitment,
  );
  let active = 0;
  let peak = 0;
  io.publicPayload.mockImplementation(async (hash) => {
    peak = Math.max(peak, ++active);
    await new Promise<void>((resolve) => setImmediate(resolve));
    active--;
    return {
      ok: true,
      payloadEnvelopeCbor: Buffer.from(all[hashes.indexOf(hash)]!.bytes),
    };
  });
  const watcher = await runtime();
  const pass = async (count = entries.length) => {
    io.publicPayload.mockClear();
    await watcher.reconcile(observation(entries.slice(0, count)), false);
    expect(watcher.status().phase).toBe("ready");
    return io.publicPayload.mock.calls.map(([hash]) => hash).sort();
  };
  try {
    const cold = await pass(5 * n);
    expect(peak).toBe(n);
    expect(cold).toEqual([
      ...hashes.slice(0, n),
      ...hashes.slice(4 * n, 5 * n),
    ]);
    expect(watcher.status().pendingHeaders).toEqual(hashes.slice(n, 4 * n));
    const arrival = await pass();
    expect(arrival).toEqual(
      expect.arrayContaining([
        ...hashes.slice(n, 2 * n),
        ...hashes.slice(5 * n),
      ]),
    );
    await pass();
    expect(watcher.status().pendingHeaders).toEqual([]);
    const repeated = new Set<string>();
    for (let i = 0; i < 6; i++) {
      const next = await pass();
      expect(next).toHaveLength(n);
      next.forEach((hash) => repeated.add(hash));
      expect(watcher.status().pendingHeaders).toEqual([]);
    }
    expect(repeated).toEqual(new Set(hashes));
    watcher.invalidateForRollback();
    expect(await pass(5 * n)).toEqual(cold);
    expect(watcher.status().pendingHeaders).toEqual(hashes.slice(n, 4 * n));
  } finally {
    await watcher.close();
  }
});

it("rechecks a previously served attestation before Open expires and refuses a wrong copy", async () => {
  vi.useFakeTimers({ toFake: ["Date"] });
  const now = 1_800_000_000_000;
  vi.setSystemTime(now);
  const window = SELECTED_DEPLOYMENT_PROFILE.timing.da_challenge_window_ms;
  const first = fixture("40", BigInt(now - window + 240_000));
  const entries = [
    first,
    ...Array.from({ length: 2 * MAX_COMMIT_BLOCKS - 1 }, (_, i) =>
      fixture((0x41 + i).toString(16), BigInt(now)),
    ),
  ];
  const state = observation(entries.map(({ attested }) => attested));
  const { headerHash } = first.attested;
  io.attestedCommitment.mockImplementation(
    async (_, hash) =>
      entries.find((x) => x.attested.headerHash === hash)!.commitment,
  );
  io.publicPayload.mockResolvedValue({
    ok: true,
    payloadEnvelopeCbor: Buffer.from(first.bytes),
  });
  io.utxos = [
    utxo(0, TIMEOUT_COLLATERAL, "f1"),
    utxo(1, OPENING + 100n * ADA, "f2"),
  ];
  const watcher = await runtime();
  try {
    await watcher.reconcile(state, true);
    await watcher.reconcile(state, true);
    expect(watcher.status().pendingHeaders).toEqual([]);
    expect(actions()).toEqual([]);
    // The first append has just rotated to the back. Only the approaching
    // cutoff forces it ahead of the next batch on this pass.
    vi.setSystemTime(now + 120_000);
    io.publicPayload.mockImplementation(async (hash) => ({
      ok: true,
      payloadEnvelopeCbor:
        hash === headerHash ? Buffer.from([0]) : Buffer.from(first.bytes),
    }));
    await watcher.reconcile(state, true);
    expect(actions()).toEqual([[headerHash, "open"]]);
    expect(watcher.status().pendingHeaders).toEqual([headerHash]);
    vi.setSystemTime(now + 240_000);
    io.publicPayload.mockClear();
    await watcher.reconcile(state, false);
    expect(watcher.status().missedOpenDeadlines).toEqual([headerHash]);
    expect(
      io.publicPayload.mock.calls.some(([hash]) => hash === headerHash),
    ).toBe(false);
    expect(
      (await watcher.pendingAvailabilityHeaders(state)).get(headerHash),
    ).toBe("open_expired");
  } finally {
    await watcher.close();
    vi.useRealTimers();
  }
});
