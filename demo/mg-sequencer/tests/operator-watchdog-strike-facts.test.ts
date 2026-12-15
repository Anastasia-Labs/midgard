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
  totalFees: 0n,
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
  it("has no commit time and leaves appends open for a root-only queue", () => {
    expect(stateQueueStrikeFactsOf(queue([]))).toEqual({
      tailBlockTimeMs: null,
      appendHalted: false,
    });
  });

  it("leaves commits open for unchallenged or Challenged nodes when correction_lock is Idle", () => {
    expect(
      stateQueueStrikeFactsOf(
        queue([element(5_000n, null), element(9_000n, null)]),
      ),
    ).toEqual({ tailBlockTimeMs: 9_000n, appendHalted: false });
    // A Challenged head or non-head no longer blocks commits on-chain.
    expect(
      stateQueueStrikeFactsOf(
        queue([element(5_000n, CHALLENGED), element(9_000n, null)]),
      ),
    ).toEqual({ tailBlockTimeMs: 9_000n, appendHalted: false });
    expect(
      stateQueueStrikeFactsOf(
        queue([element(5_000n, null), element(9_000n, CHALLENGED)]),
      ),
    ).toEqual({ tailBlockTimeMs: 9_000n, appendHalted: false });
    const idleLock = {
      datum: "Idle",
    } as unknown as SDK.CorrectionLockUTxO;
    expect(
      stateQueueStrikeFactsOf(queue([element(5_000n, CHALLENGED)]), idleLock),
    ).toEqual({ tailBlockTimeMs: 5_000n, appendHalted: false });
  });

  it("halts strikes on proven fraud anywhere in the queue or a locked correction_lock", () => {
    // Fraud on head halts strikes.
    expect(
      stateQueueStrikeFactsOf(
        queue([element(5_000n, null, "ef".repeat(32)), element(9_000n, null)]),
      ),
    ).toEqual({ tailBlockTimeMs: 9_000n, appendHalted: true });
    // Fraud on a non-head node also halts strikes (honest operators stop appending).
    expect(
      stateQueueStrikeFactsOf(
        queue([element(5_000n, null), element(9_000n, null, "ef".repeat(32))]),
      ),
    ).toEqual({ tailBlockTimeMs: 9_000n, appendHalted: true });
    // A locked correction_lock blocks commits on-chain and holds strikes.
    const locked = {
      datum: {
        Locked: {
          target_header_hash: "ab".repeat(28),
          correction_identity: {
            FraudProof: { fraud_proof_asset_name: "cd".repeat(32) },
          },
        },
      },
    } as unknown as SDK.CorrectionLockUTxO;
    expect(
      stateQueueStrikeFactsOf(queue([element(5_000n, null)]), locked),
    ).toEqual({ tailBlockTimeMs: 5_000n, appendHalted: true });
  });

  it("reads strike facts from O(1) LandedStateQueueBoundary inputs", () => {
    const root = element(null, null);
    const tail = element(12_000n, null);
    const boundary = (hasProvenFraud: boolean) =>
      ({
        view: {
          generation: 1,
          point: { slot: 1, hash: Buffer.alloc(32) },
          height: 1,
        },
        healthy: true,
        reason: null,
        detail: null,
        blockCount: 2,
        policyOutputCount: 3,
        root,
        head: element(5_000n, CHALLENGED),
        tail,
        hasProvenFraud,
      }) as Parameters<typeof stateQueueStrikeFactsOf>[0];
    expect(
      stateQueueStrikeFactsOf(boundary(false), {
        datum: "Idle",
      } as unknown as SDK.CorrectionLockUTxO),
    ).toEqual({ tailBlockTimeMs: 12_000n, appendHalted: false });
    expect(
      stateQueueStrikeFactsOf(boundary(true), {
        datum: "Idle",
      } as unknown as SDK.CorrectionLockUTxO),
    ).toEqual({ tailBlockTimeMs: 12_000n, appendHalted: true });
    expect(
      stateQueueStrikeFactsOf(boundary(false), {
        datum: {
          Locked: {
            target_header_hash: "ab".repeat(28),
            correction_identity: {
              FraudProof: { fraud_proof_asset_name: "cd".repeat(32) },
            },
          },
        },
      } as unknown as SDK.CorrectionLockUTxO),
    ).toEqual({ tailBlockTimeMs: 12_000n, appendHalted: true });
  });

  it("reads nothing from an unhealthy queue", () => {
    expect(
      stateQueueStrikeFactsOf(queue([element(5_000n, null)], false)),
    ).toBeNull();
  });
});
