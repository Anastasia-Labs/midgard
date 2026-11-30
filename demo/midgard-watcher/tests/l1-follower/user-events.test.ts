/**
 * The watcher's user events read from follower facts
 * (`createWatcherFollowerUserEvents`): a deposit, a withdrawal and a forced
 * order read at a state-queue header's cutoff (the commit's block, through
 * the commit's transaction index), refused when admitted after it, and
 * fenced by the store's rewinds, resets and close. The header is the
 * store's own observation of a synthetic Init/Commit pair.
 */
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";
import { afterEach, describe, expect, it } from "vitest";

import { RELEASE_FINALITY_DEPTH } from "../../src/indexers/authenticated-state-queue-observation.parse-persisted-header.js";
import { L1_PROOF_EVENT_PRUNED } from "../../src/l1-follower/proof-retention.js";
import { WatcherUserEventUnavailable } from "../../src/l1-follower/user-events.js";
import type { WatcherUserEvent } from "../../src/verification/user-event.js";
import {
  FIXTURE_LIST_INCLUSION_TIME,
  type FollowerUserEvents,
  followerUserEventsDeployment,
  FORCED_ORDER_INCLUSION_TIME,
  forcedOrderBurnTransaction,
  forcedOrderTransaction,
  listOrderRetirementTransaction,
  listOrderTransaction,
  openFollowerUserEvents,
  PLACEHOLDER_FORCED_PAYLOAD,
  syntheticChain,
  transactionHash,
  type UserEventId,
  userEventId,
} from "../support/follower-user-events-fixture.js";
import {
  commitTransaction,
  createSyntheticStateQueueHeader,
  initializationTransaction,
} from "../support/state-queue-observation-fixture.commit-transaction.js";

const deployment = await followerUserEventsDeployment();
const K = RELEASE_FINALITY_DEPTH + 2;

const opened: FollowerUserEvents[] = [];
afterEach(async () => {
  await Promise.all(opened.splice(0).map((follower) => follower.close()));
});

const ID = Object.freeze({
  deposit: userEventId("d1"),
  withdrawal: userEventId("e1"),
  forced: userEventId("f1"),
  depositAfterCommit: userEventId("d2"),
  forcedAfterCommit: userEventId("f2"),
  depositLaterBlock: userEventId("d3"),
  neverAdmitted: userEventId("d4"),
});

/**
 * Init, then the commit's block: a deposit, a withdrawal and a forced
 * order before the commit (indexes 0-2), the commit (3), a deposit and a
 * forced order after it (4, 5); then a block with another deposit, and
 * empty blocks until the commit is release-deep.
 */
const commitChain = async () => {
  const follower = await openFollowerUserEvents({ deployment, k: K });
  opened.push(follower);
  const chain = syntheticChain();
  const initializationTx = initializationTransaction(deployment.authority);
  const commitTx = commitTransaction(
    deployment.authority,
    transactionHash(initializationTx),
    createSyntheticStateQueueHeader(),
  );
  const forcedTx = forcedOrderTransaction(deployment, ID.forced);
  const initializationBlock = chain.next([initializationTx]);
  const commitBlock = chain.next([
    listOrderTransaction(deployment, "deposit", ID.deposit),
    listOrderTransaction(deployment, "withdrawal", ID.withdrawal),
    forcedTx,
    commitTx,
    listOrderTransaction(deployment, "deposit", ID.depositAfterCommit),
    forcedOrderTransaction(deployment, ID.forcedAfterCommit),
  ]);
  const laterBlock = chain.next([
    listOrderTransaction(deployment, "deposit", ID.depositLaterBlock),
  ]);
  chain.empties(RELEASE_FINALITY_DEPTH - 2);
  await follower.apply(chain.blocks);
  const observation = await follower.observe();
  expect(observation.finalizedHeaders).toHaveLength(1);
  const header = observation.finalizedHeaders[0]!;
  expect(header.observedTransactionHash).toBe(transactionHash(commitTx));
  expect(header.observedBlockHash).toBe(commitBlock.point.blockHash);
  return {
    follower,
    chain,
    header,
    forcedTx,
    initializationBlock,
    commitBlock,
    laterBlock,
  };
};

type Setup = Awaited<ReturnType<typeof commitChain>>;

const eventFor = (
  setup: Setup,
  kind: "deposit" | "withdrawal" | "forced_order",
  event: UserEventId,
): Promise<WatcherUserEvent> =>
  setup.follower.userEvents.event({
    kind,
    eventId: event.cborHex,
    throughHeader: setup.header,
  });

const unavailable = async (
  read: Promise<unknown>,
  message: RegExp,
): Promise<void> => {
  const error = await read.then(
    () => undefined,
    (cause: unknown) => cause,
  );
  expect(error).toBeInstanceOf(WatcherUserEventUnavailable);
  expect((error as Error).message).toMatch(message);
};

describe("watcher user events from follower facts", () => {
  it("reads a deposit, a withdrawal and a forced order admitted before the commit in its block", async () => {
    const setup = await commitChain();
    const cases = [
      ["deposit", ID.deposit, 0, deployment.scripts.deposit.policyId],
      ["withdrawal", ID.withdrawal, 1, deployment.scripts.withdrawal.policyId],
      ["forced_order", ID.forced, 2, deployment.scripts.forcedOrder.policyId],
    ] as const;
    const read = new Map<string, WatcherUserEvent>();
    for (const [kind, event, transactionIndex, policyId] of cases) {
      const found = await eventFor(setup, kind, event);
      read.set(kind, found);
      expect(found).toMatchObject({
        kind,
        eventId: event.cborHex,
        nonceOutRef: event.nonce,
        policyId,
        assetNameHex: event.key,
        admission: {
          blockHash: setup.commitBlock.point.blockHash,
          slot: setup.commitBlock.point.slot,
          blockNo: setup.commitBlock.point.blockNo,
          transactionIndex: transactionIndex.toString(),
          outputIndex: "0",
        },
      });
    }
    const deposit = read.get("deposit")!;
    expect(deposit.inclusionTime).toBe(FIXTURE_LIST_INCLUSION_TIME.toString());
    expect(deposit.originalAssetsCborHex).not.toBeNull();
    const forced = read.get("forced_order")!;
    expect(forced).toMatchObject({
      inclusionTime: FORCED_ORDER_INCLUSION_TIME.toString(),
      originalAssetsCborHex: null,
      eventCborHex: Data.to(
        {
          id: ID.forced.id,
          tx: {
            tx_id: PLACEHOLDER_FORCED_PAYLOAD.tx_id,
            transaction_commitment:
              PLACEHOLDER_FORCED_PAYLOAD.transaction_commitment,
            submitted_source: PLACEHOLDER_FORCED_PAYLOAD.submitted_source,
          },
        },
        SDK.TxOrderEvent,
      ),
      admission: { transactionHash: transactionHash(setup.forcedTx) },
    });
  });

  it("refuses an event admitted after the cutoff, in the commit's block or later, or never", async () => {
    const setup = await commitChain();
    await unavailable(
      eventFor(setup, "deposit", ID.depositAfterCommit),
      /is not admitted by the cutoff/u,
    );
    await unavailable(
      eventFor(setup, "forced_order", ID.forcedAfterCommit),
      /is not admitted by the cutoff/u,
    );
    await unavailable(
      eventFor(setup, "deposit", ID.depositLaterBlock),
      /is not admitted by the cutoff/u,
    );
    await unavailable(
      eventFor(setup, "deposit", ID.neverAdmitted),
      /is not admitted by the cutoff/u,
    );
    // The withdrawal list holds no deposit's id.
    await unavailable(
      eventFor(setup, "withdrawal", ID.deposit),
      /is not admitted by the cutoff/u,
    );
  });

  it("fences a header cutoff with no event read: kept across a rewind above it, retired by a rewind removing it, a reset and close; a fresh read then refuses", async () => {
    const setup = await commitChain();
    const rewound = await setup.follower.userEvents.headerFence(setup.header);
    await setup.follower.rewindTo(setup.commitBlock.point);
    expect(rewound.current()).toBe(true);
    await expect(rewound.refresh()).resolves.toBeUndefined();
    await setup.follower.rewindTo(setup.initializationBlock.point);
    expect(rewound.current()).toBe(false);
    await expect(rewound.refresh()).rejects.toThrow(
      "the header cutoff was retired by an L1 rewind",
    );
    // A new fence or read at the removed header finds no commit to cut off at.
    await unavailable(
      setup.follower.userEvents.headerFence(setup.header),
      /commit transaction is not stored/u,
    );
    await unavailable(
      eventFor(setup, "deposit", ID.deposit),
      /commit transaction is not stored/u,
    );

    const again = await commitChain();
    const afterReset = await again.follower.userEvents.headerFence(
      again.header,
    );
    await again.follower.reset();
    expect(afterReset.current()).toBe(false);
    await expect(afterReset.refresh()).rejects.toThrow(
      "the header cutoff was retired by an L1 rewind",
    );

    const third = await commitChain();
    const afterClose = await third.follower.userEvents.headerFence(
      third.header,
    );
    third.follower.userEvents.close();
    expect(afterClose.current()).toBe(false);
    await expect(afterClose.refresh()).rejects.toThrow(
      "the header cutoff was retired by an L1 rewind",
    );
    await unavailable(
      eventFor(third, "deposit", ID.deposit),
      /an L1 rewind removed the cutoff during the read/u,
    );
  });

  it("answers unavailable for a forced order whose history pruning removed", async () => {
    const follower = await openFollowerUserEvents({ deployment, k: K });
    opened.push(follower);
    const chain = syntheticChain();
    const initializationTx = initializationTransaction(deployment.authority);
    const commitTx = commitTransaction(
      deployment.authority,
      transactionHash(initializationTx),
      createSyntheticStateQueueHeader(),
    );
    const forcedTx = forcedOrderTransaction(deployment, ID.forced);
    chain.next([initializationTx]);
    chain.next([forcedTx, commitTx]);
    // The order is consumed and its token burned: its unit leaves L1.
    chain.next([forcedOrderBurnTransaction(deployment, ID.forced, forcedTx)]);
    chain.empties(RELEASE_FINALITY_DEPTH - 2);
    await follower.apply(chain.blocks);
    const header = (await follower.observe()).finalizedHeaders[0]!;
    // An open objective pins the header; the forced order's unit is not
    // held until a capture names it.
    await expect(
      follower.proofRetention.pin({
        category: "validationTraceDispute",
        headerHash: header.headerHash,
      }),
    ).resolves.toEqual({ kind: "pinned" });
    chain.empties(K + 2);
    await follower.apply(chain.blocks.slice(-(K + 2)));
    await follower.pruneAll();
    await unavailable(
      follower.userEvents.event({
        kind: "forced_order",
        eventId: ID.forced.cborHex,
        throughHeader: header,
      }),
      /history was pruned/u,
    );
  });

  it("refuses a cutoff whose block hash is not the stored block at the commit's slot", async () => {
    const setup = await commitChain();
    const moved = { ...setup.header, observedBlockHash: "00".repeat(32) };
    await unavailable(
      setup.follower.userEvents.headerFence(moved),
      /is not the stored block at slot/u,
    );
    await unavailable(
      setup.follower.userEvents.event({
        kind: "deposit",
        eventId: ID.deposit.cborHex,
        throughHeader: moved,
      }),
      /is not the stored block at slot/u,
    );
  });
});

/**
 * A deposit admitted before the commit, retired in the next block, and the
 * commit made release-deep: the retired event's row prunes once its
 * retirement is k deep, unless a hold under an open objective keeps it.
 */
const retiredDepositChain = async () => {
  const follower = await openFollowerUserEvents({ deployment, k: K });
  opened.push(follower);
  const chain = syntheticChain();
  const initializationTx = initializationTransaction(deployment.authority);
  const depositTx = listOrderTransaction(deployment, "deposit", ID.deposit);
  chain.next([initializationTx]);
  chain.next([
    depositTx,
    commitTransaction(
      deployment.authority,
      transactionHash(initializationTx),
      createSyntheticStateQueueHeader(),
    ),
  ]);
  chain.next([
    listOrderRetirementTransaction(
      deployment,
      "deposit",
      ID.deposit,
      depositTx,
    ),
  ]);
  chain.empties(RELEASE_FINALITY_DEPTH - 2);
  await follower.apply(chain.blocks);
  const header = (await follower.observe()).finalizedHeaders[0]!;
  const target = {
    category: "validationTraceDispute",
    headerHash: header.headerHash,
  };
  const deposit = () =>
    follower.userEvents.event({
      kind: "deposit",
      eventId: ID.deposit.cborHex,
      throughHeader: header,
    });
  /** Applies K + 2 empty blocks, so the retirement is past k, and prunes. */
  const pastK = async () => {
    chain.empties(K + 2);
    await follower.apply(chain.blocks.slice(-(K + 2)));
    await follower.pruneAll();
  };
  return { follower, target, deposit, pastK };
};

describe("watcher user events held past k for an open objective", () => {
  it("reads a retired deposit past k once a capture under the header's pin held it", async () => {
    const { follower, target, deposit, pastK } = await retiredDepositChain();
    await expect(follower.proofRetention.pin(target)).resolves.toEqual({
      kind: "pinned",
    });
    const first = await deposit();
    await pastK();
    await expect(deposit()).resolves.toEqual(first);
    expect(follower.proofRetention.readiness()).toEqual([]);
    // Released, the row prunes as any retired event's does.
    await follower.proofRetention.release(target);
    await follower.pruneAll();
    await unavailable(deposit(), /rows were pruned/u);
  });

  it("names a deposit pruned before a hold held it, until the objective is released", async () => {
    const { follower, target, deposit, pastK } = await retiredDepositChain();
    await follower.proofRetention.pin(target);
    await pastK();
    await unavailable(deposit(), /rows were pruned/u);
    expect(follower.proofRetention.readiness()).toEqual([
      expect.objectContaining({ reason: L1_PROOF_EVENT_PRUNED }),
    ]);
    await follower.proofRetention.release(target);
    expect(follower.proofRetention.readiness()).toEqual([]);
  });

  it("names a pruned deposit read for no open objective, apart from one never admitted", async () => {
    const { follower, deposit, pastK } = await retiredDepositChain();
    await pastK();
    await unavailable(deposit(), /rows were pruned/u);
    expect(follower.proofRetention.readiness()).toEqual([]);
  });
});
