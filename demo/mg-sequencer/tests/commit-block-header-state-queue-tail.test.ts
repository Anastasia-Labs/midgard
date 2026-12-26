import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { SqlClient } from "@effect/sql";
import { it as effectIt } from "@effect/vitest";
import { toUnit, type UTxO } from "@lucid-evolution/lucid";
import { Effect, Fiber, TestClock } from "effect";
import { describe, expect, it } from "vitest";

import { resolveLiveTailCommitBase } from "../src/workers/commit-block-header/pending-journal.js";
import {
  fetchExpectedStateQueueTailLocal,
  prepareCommitBlocks,
} from "../src/workers/commit-block-header/state-queue.js";
import { seedLandedStateQueue } from "./helpers/landed-state-queue.js";
import { provideDatabaseLayers } from "./utils.js";

const policyId = "aa".repeat(28);
const stateQueueAddress =
  "addr_test1wzylc3gg4h37gt69yx057gkn4egefs5t9rsycmryecpsenswtdp58";

const headerFixture = (overrides: Partial<SDK.Header> = {}): SDK.Header => ({
  prevUtxosRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  utxosRoot: "11".repeat(32),
  withdrawalsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  depositsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  transitionTraceRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  eventToStepRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  withdrawalCount: 0n,
  forcedTransactionCount: 0n,
  l2TransactionCount: 0n,
  depositCount: 0n,
  totalEventCount: 0n,
  transitionStepCount: 0n,
  validationTraceCount: 0n,
  startTime: 1_000n,
  endTime: 2_000n,
  blockSlot: 0n,
  expectedNetworkId: 0n,
  minFeeA: 0n,
  minFeeB: 0n,
  totalFees: 0n,
  prevHeaderHash: "22".repeat(28),
  operatorVkey: "33".repeat(28),
  protocolVersion: 1n,
  ...overrides,
});

// Timer cases cover the committee deadline and a slower Celestia RPC.
// The first proof is mandatory. Only optional work may time out into a prefix.
for (const [delay, expected] of [
  [22_000, 18],
  [52_000, 7],
  [1_000, 20],
] as const) {
  effectIt.effect(`reserves L1 build time with ${delay}ms DA responses`, () =>
    Effect.gen(function* () {
      let now = 0;
      const header = headerFixture({ endTime: 419_000n });
      const candidates = Array.from({ length: 20 }, () => ({
        utxosRoot: header.utxosRoot,
        txsRoot: header.transactionsRoot,
        depositsRoot: header.depositsRoot,
        withdrawalsRoot: header.withdrawalsRoot,
        transitionCommitments: SDK.EMPTY_HEADER_TRANSITION_COMMITMENTS,
        totalFees: 0n,
        prepareDaCommitProof: () =>
          Effect.gen(function* () {
            yield* Effect.sleep(delay);
            now += delay;
            return {
              daCommitProof: SDK.makeCelestiaDaCommitProof({
                verifierScriptHash: policyId,
                headerHash: "22".repeat(28),
                height: 1n,
                shareCommitment: Buffer.alloc(32),
              }),
            };
          }),
      }));
      const worker = yield* Effect.fork(
        prepareCommitBlocks(
          { utxosByOutRef: async () => [] },
          header,
          candidates,
          419_000,
          419_000,
          () => now,
        ),
      );
      yield* TestClock.adjust(399_001);
      const result = yield* Fiber.poll(worker);
      expect(result._tag).toBe("Some");
      const { blocks } = yield* Fiber.join(worker);
      expect(blocks).toHaveLength(expected);
      expect(now).toBe(expected * delay);
    }),
  );
}

const makeTail = async ({
  txHash = "44".repeat(32),
  outputIndex = 0,
  header = headerFixture(),
  next = "Empty",
}: {
  readonly txHash?: string;
  readonly outputIndex?: number;
  readonly header?: SDK.Header;
  readonly next?: SDK.LinkedListNodeView["next"];
} = {}): Promise<SDKStateQueue.StateQueueUTxO> => {
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const assetName = SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + headerHash;
  const datum: SDK.LinkedListNodeView = {
    key: { Key: { key: headerHash } },
    next,
    data: SDK.castStateQueueNodeToData({
      proven_fraud: null,
      header,
      block_time: header.endTime,
      da_commitment: "00".repeat(32),
      availability_challenge: null,
    }) as SDK.LinkedListNodeView["data"],
  };
  const utxo: UTxO = {
    txHash,
    outputIndex,
    address: stateQueueAddress,
    assets: {
      lovelace: 3_000_000n,
      [toUnit(policyId, assetName)]: 1n,
    },
    datum: SDK.encodeLinkedListNodeView(datum),
  };
  return { utxo, datum, assetName };
};

const config: SDKStateQueue.StateQueueFetchConfig = {
  stateQueueAddress,
  stateQueuePolicyId: policyId,
};

const contracts = {
  stateQueue: {
    spendingScriptAddress: stateQueueAddress,
    policyId,
  },
} as unknown as SDK.MidgardValidators;

/** The confirmed-state root, linking to the node keyed `next`. */
const rootLinkingTo = (next: string): UTxO => ({
  txHash: "00".repeat(32),
  outputIndex: 0,
  address: stateQueueAddress,
  assets: {
    lovelace: 3_000_000n,
    [toUnit(policyId, SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME)]: 1n,
  },
  datum: SDK.encodeLinkedListNodeView({
    key: "Empty",
    next: { Key: { key: next } },
    data: SDK.castConfirmedStateToData({
      headerHash: "22".repeat(28),
      prevHeaderHash: "00".repeat(28),
      utxoRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      startTime: 0n,
      endTime: 0n,
      protocolVersion: 1n,
      eventBlocksCount: 0n,
      mmrRoot: "00".repeat(32),
    }) as SDK.LinkedListNodeView["data"],
  }),
});

const keyOf = (node: SDKStateQueue.StateQueueUTxO): string =>
  node.datum.key === "Empty" ? "" : node.datum.key.Key.key;

/** `effect` over the landed queue: the root, then `nodes` in list order. */
const overLandedQueue = <A, E>(
  nodes: readonly SDKStateQueue.StateQueueUTxO[],
  effect: Effect.Effect<A, E, SqlClient.SqlClient>,
  extra: readonly UTxO[] = [],
) =>
  Effect.runPromise(
    provideDatabaseLayers(
      Effect.zipRight(
        seedLandedStateQueue(
          {
            spendingScriptAddress: stateQueueAddress,
            policyId: config.stateQueuePolicyId,
          },
          [
            rootLinkingTo(keyOf(nodes[0]!)),
            ...nodes.map((node) => node.utxo),
            ...extra,
          ],
        ),
        effect,
      ),
    ),
  );

describe("commit-block expected state-queue tail lookup (landed queue)", () => {
  it("returns the expected tail unchanged while it is the landed tail", async () => {
    const expected = await makeTail();
    const actual = await overLandedQueue(
      [expected],
      fetchExpectedStateQueueTailLocal(config, expected),
    );
    expect(actual).toBe(expected);
  });

  it("accepts an out-ref replacement that preserves the logical tail header", async () => {
    const expected = await makeTail();
    const replacement = await makeTail({
      txHash: "55".repeat(32),
      outputIndex: 1,
    });

    const actual = await overLandedQueue(
      [replacement],
      resolveLiveTailCommitBase(contracts, expected),
    );

    expect(actual.utxo.txHash).toBe(replacement.utxo.txHash);
    expect(actual.utxo.outputIndex).toBe(replacement.utxo.outputIndex);
  });

  it("classifies the expected NFT becoming a non-tail as a stale commit base", async () => {
    const expected = await makeTail();
    const newTail = await makeTail({
      txHash: "77".repeat(32),
      header: headerFixture({ startTime: 2_000n, endTime: 3_000n }),
    });
    const advanced = await makeTail({
      txHash: "66".repeat(32),
      next: { Key: { key: keyOf(newTail) } },
    });

    const outcome = await overLandedQueue(
      [advanced, newTail],
      Effect.either(resolveLiveTailCommitBase(contracts, expected)),
    );
    expect(outcome).toMatchObject({
      _tag: "Left",
      left: {
        _tag: "StateQueueError",
        message:
          "Commit base is stale; aborting block build before creating a pending journal",
      },
    });
  });

  it("fails closed when the expected unit is gone, and when it is duplicated", async () => {
    const expected = await makeTail();
    const other = await makeTail({
      txHash: "99".repeat(32),
      header: headerFixture({ startTime: 2_000n, endTime: 3_000n }),
    });
    const missingOutcome = await overLandedQueue(
      [other],
      Effect.either(resolveLiveTailCommitBase(contracts, expected)),
    );
    expect(missingOutcome).toMatchObject({
      _tag: "Left",
      left: {
        _tag: "StateQueueError",
        message:
          "Commit base is stale; aborting block build before creating a pending journal",
      },
    });

    // A second live output under the same key makes the landed queue
    // unhealthy: the commit stops on the named reason.
    const duplicate = await makeTail({ txHash: "88".repeat(32) });
    const duplicateOutcome = await overLandedQueue(
      [expected],
      Effect.either(fetchExpectedStateQueueTailLocal(config, expected)),
      [duplicate.utxo],
    );
    expect(duplicateOutcome).toMatchObject({
      _tag: "Left",
      left: {
        _tag: "StateQueueError",
        message: expect.stringContaining(
          "The landed state queue is unhealthy (duplicate_key)",
        ),
      },
    });
  });
});
