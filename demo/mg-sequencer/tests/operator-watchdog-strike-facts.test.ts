/**
 * The landed-queue facts the operator watchdog holds a takeover on: the
 * tail's commit time and when the queue stops accepting appends.
 */
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { describe, expect, it } from "vitest";

import { stateQueueStrikeFactsOf } from "../src/l1-operator-set/strike-facts.js";
import type {
  LandedStateQueue,
  LandedStateQueueElement,
} from "../src/l1-state-queue/index.js";

const header: SDK.Header = {
  ...SDK.EMPTY_HEADER_TRANSITION_COMMITMENTS,
  prevUtxosRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  utxosRoot: "77".repeat(32),
  withdrawalsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  depositsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  startTime: 0n,
  endTime: 1_000n,
  blockSlot: 0n,
  expectedNetworkId: 0n,
  minFeeA: 0n,
  minFeeB: 0n,
  prevHeaderHash: "88".repeat(28),
  operatorVkey: "99".repeat(28),
  protocolVersion: 1n,
};

const COMMITMENT = "11".repeat(32);
const CHALLENGED: SDK.DaAvailabilityChallengeStatus = {
  Challenged: {
    challenge_asset_name: "22".repeat(32),
  },
};

const element = (
  blockTimeMs: bigint | null,
  challenge: SDK.DaAvailabilityChallengeStatus | null,
  provenFraud: string | null = null,
): LandedStateQueueElement => ({
  outRef: `${"ab".repeat(32)}#0`,
  element: {
    datum: {
      data:
        blockTimeMs === null
          ? null
          : SDK.castStateQueueNodeToData({
              header,
              block_time: blockTimeMs,
              da_commitment: COMMITMENT,
              availability_challenge: challenge,
              proven_fraud: provenFraud,
            }),
    },
  } as unknown as SDKStateQueue.StateQueueUTxO,
  headerHash: "cd".repeat(28),
  endTimeMs: 1_000n,
  blockTimeMs,
  daStatus:
    blockTimeMs === null
      ? null
      : SDK.daAvailabilityNodeIdentity(COMMITMENT, challenge),
  problems: [],
  created: null,
});

const queue = (
  nodes: readonly LandedStateQueueElement[],
  healthy = true,
): LandedStateQueue =>
  ({
    healthy,
    reason: null,
    detail: null,
    root: element(null, null),
    nodes,
    strays: [],
    policyOutputCount: nodes.length + 1,
  }) as unknown as LandedStateQueue;

describe("state-queue strike facts", () => {
  it("has no commit time and no closed fence for a root-only queue", () => {
    expect(stateQueueStrikeFactsOf(queue([]))).toEqual({
      tailBlockTimeMs: null,
      appendFenceClosesAtMs: null,
    });
  });

  it("leaves the append fence open for unchallenged pre-committed nodes", () => {
    expect(
      stateQueueStrikeFactsOf(
        queue([element(5_000n, null), element(9_000n, null)]),
      ),
    ).toEqual({ tailBlockTimeMs: 9_000n, appendFenceClosesAtMs: null });
  });

  it("closes the fence for good on a challenged or fraud-proven head", () => {
    for (const head of [
      element(5_000n, CHALLENGED),
      element(5_000n, null, "ef".repeat(32)),
    ])
      expect(
        stateQueueStrikeFactsOf(queue([head, element(9_000n, null)])),
      ).toEqual({ tailBlockTimeMs: 9_000n, appendFenceClosesAtMs: 0n });
    // A challenged node behind the head leaves appends to the head's fence.
    expect(
      stateQueueStrikeFactsOf(
        queue([element(5_000n, null), element(9_000n, CHALLENGED)]),
      ),
    ).toEqual({ tailBlockTimeMs: 9_000n, appendFenceClosesAtMs: null });
  });

  it("reads nothing from an unhealthy queue", () => {
    expect(
      stateQueueStrikeFactsOf(queue([element(5_000n, null)], false)),
    ).toBeNull();
  });
});
