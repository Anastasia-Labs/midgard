import { expect, it } from "vitest";

import { selectWatcherAvailabilityAction } from "../../src/availability/action.js";
import { utxo } from "../support/availability-challenge-fixture.js";
import {
  actions,
  ADA,
  io,
  liveChallenge,
  observation,
  openLanded,
  runtime,
  timedOut,
  workflowLive,
} from "./concurrent-challenges.fixture.js";

const detached = () => {
  const { challenged } = liveChallenge("72");
  return {
    ...challenged,
    queue: undefined,
    terminalDatum: { ...challenged.terminalDatum!, detached: true },
  };
};

it("settles the discarded challenge at the response deadline and closes without a second timeout", () => {
  const challenge = detached();
  const record = challenge.recordDatum!;
  const window = { inclusiveValidityUpper: 1n, daChallengeWindowMs: 1n };
  const select = (now: bigint) =>
    selectWatcherAvailabilityAction(challenge, false, now, window);
  expect(select(record.response_deadline - 1n)).toBeNull();
  expect(select(record.response_deadline)).toMatchObject({
    action: "settle",
    challengeAssetName: record.challenge_asset_name,
    tranche: challenge.tranches[0],
  });
  expect(
    selectWatcherAvailabilityAction(
      timedOut(challenge),
      false,
      record.response_deadline,
      window,
    ),
  ).toEqual({
    action: "close",
    challengeAssetName: record.challenge_asset_name,
  });
});

it("rediscovers a detached refund without a queue and keeps a later Open for that header live", async () => {
  const old = timedOut(detached());
  openLanded(old.headerHash);
  // Only collateral. Fees come from the spent challenge outputs.
  io.utxos = [utxo(0, 5n * ADA, "b1")];
  const watcher = await runtime();
  try {
    io.detachedSnapshots.mockResolvedValueOnce([old]);
    await watcher.reconcile(observation([]), true);
    expect(actions()).toEqual([[old.headerHash, "close"]]);
    expect(workflowLive(old.headerHash)).toBe(true);
    expect(io.publicPayload).not.toHaveBeenCalled();
    expect(io.timeouts).toEqual([]);
    watcher.invalidateForRollback();
    await watcher.reconcile(observation([]), true);
    expect(actions()).toHaveLength(1);
  } finally {
    await watcher.close();
  }
});
