import { performance } from "node:perf_hooks";

import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import {
  Deferred,
  Effect,
  Either,
  Fiber,
  Layer,
  Logger,
  LogLevel,
  Option,
  Ref,
} from "effect";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";

import { NodeConfig } from "../src/services/config.make-config.js";
import {
  FollowerWrite,
  FollowerWriteFixture,
  type FollowerWritePermit,
} from "../src/services/follower-write-gate.js";
import { Globals } from "../src/services/globals.globals.js";
import { withL1ControlPlane } from "../src/services/globals.l1-control-plane.js";
import {
  INTENT_JOURNAL_NO_VIEW,
  IntentJournal,
  IntentJournalWithoutFollower,
} from "../src/services/intent-journal.js";
import {
  LANDED_QUEUE_VISIBILITY_BUDGET_MS,
  type StateQueueSnapshot,
  type StateQueueSnapshotReason,
} from "../src/services/landed-state-queue.js";
import { Lucid as LucidService } from "../src/services/lucid.js";
import { MidgardContracts } from "../src/services/midgard-contracts.make-midgard-contract-runtime.js";
import { TEST_PLAN } from "./helpers/intent-journal.js";
import { lucidServiceStub } from "./helpers/lucid-service-stub.js";

const landedStateQueueSnapshotMock = vi.hoisted(() => vi.fn());
const isLandedStateQueueHeaderLiveMock = vi.hoisted(() => vi.fn());
const buildAndSubmitMergeTxMock = vi.hoisted(() => vi.fn());
const captureMergeLocalLedgerGateMock = vi.hoisted(() => vi.fn());
const fetchCanonicalMergeCandidateReadinessMock = vi.hoisted(() => vi.fn());

vi.mock("../src/services/landed-state-queue.js", async (importOriginal) => {
  const actual =
    await importOriginal<
      typeof import("../src/services/landed-state-queue.js")
    >();
  return {
    ...actual,
    landedStateQueueSnapshot: landedStateQueueSnapshotMock,
    isLandedStateQueueHeaderLive: isLandedStateQueueHeaderLiveMock,
    awaitPostMergeSnapshot: (stateQueue: unknown) =>
      landedStateQueueSnapshotMock(stateQueue, "post_merge"),
  };
});

vi.mock("../src/transactions/state-queue/merge-to-confirmed-state.js", () => ({
  buildAndSubmitMergeTx: buildAndSubmitMergeTxMock,
  captureMergeLocalLedgerGate: captureMergeLocalLedgerGateMock,
  fetchCanonicalMergeCandidateReadiness:
    fetchCanonicalMergeCandidateReadinessMock,
  mergeSemanticSkipResult: (readiness: {
    readonly status:
      | "skipped_oldest_block_challenged"
      | "skipped_oldest_block_not_mature";
    readonly headerHash: string;
    readonly reason: string;
    readonly readyAfterUnixTime: number;
    readonly nowUnixTime: number;
  }) => ({
    status: readiness.status,
    headerHash: readiness.headerHash,
    reason: readiness.reason,
    readyAfterUnixTime: readiness.readyAfterUnixTime,
    nowUnixTime: readiness.nowUnixTime,
  }),
  slotFromUnixTime: (
    lucid: { readonly unixTimeToSlot: (ms: number) => number },
    unixTimeMs: number,
  ) => Effect.sync(() => Number(lucid.unixTimeToSlot(unixTimeMs))),
}));

import {
  mergeAction,
  MergeIntentJournalUnavailable,
} from "../src/fibers/merge.merge-action.js";
import type { MergeActionResult } from "../src/fibers/merge.registered-merge-due-work-skip.js";
import { slotAwareDueWorkRegistry } from "../src/fibers/slot-aware-due-work.js";

const fakeContracts = {
  stateQueue: {
    spendingScriptAddress: "addr_test1statequeue",
    policyId: "00".repeat(28),
  },
};

const switchToOperatorsMergingWalletMock = vi.fn();
const mainApiStub = {
  kind: "main-api",
  unixTimeToSlot: (unixTime: number) => Math.floor(unixTime / 1_000),
} as never;
const mergeApiStub = {
  kind: "merge-api",
  unixTimeToSlot: (unixTime: number) => Math.floor(unixTime / 1_000),
} as never;

const makeSnapshot = (
  parsedNodeCount: number,
  reason: StateQueueSnapshotReason = "manual_status",
): StateQueueSnapshot => ({
  snapshotId: `${reason}:root#0:tail#${parsedNodeCount.toString()}`,
  reason,
  view: { generation: 1, slot: parsedNodeCount },
  blockCount: Math.max(0, parsedNodeCount - 1),
  hasProvenFraud: false,
  root: {
    outRef: "root#0",
    headerHash: SDK.GENESIS_HEADER_HASH,
    utxo: {} as StateQueueSnapshot["root"]["utxo"],
  },
  tailCommitBase: {
    outRef: `tail#${parsedNodeCount.toString()}`,
    headerHash:
      parsedNodeCount <= 1 ? SDK.GENESIS_HEADER_HASH : "11".repeat(28),
    utxo: {} as StateQueueSnapshot["tailCommitBase"]["utxo"],
    blockEndTimeMs: 0,
    roots: {
      utxosRoot: "00".repeat(32),
      transactionsRoot: "00".repeat(32),
      depositsRoot: "00".repeat(32),
      withdrawalsRoot: "00".repeat(32),
    },
  },
});

const makeCandidate = (
  status:
    | "ready"
    | "skipped_oldest_block_challenged"
    | "skipped_oldest_block_not_mature",
  identitySuffix: string = "a",
) => {
  const headerHash = identitySuffix.repeat(56).slice(0, 56);
  const readyAfterUnixTime = 1_700_000_030_000;
  const nowUnixTime =
    status === "skipped_oldest_block_not_mature"
      ? readyAfterUnixTime - 1_000
      : readyAfterUnixTime;
  const currentDaChallenge: SDK.DaAvailabilityChallengeStatus | null =
    status === "skipped_oldest_block_challenged"
      ? { Challenged: { challenge_asset_name: "44".repeat(32) } }
      : { Published: { terminal_commitment: "22".repeat(32) } };
  const firstBlockOutRef = `${identitySuffix.repeat(64).slice(0, 64)}#0`;
  const candidateIdentity = [
    firstBlockOutRef,
    headerHash,
    currentDaChallenge === null
      ? "None"
      : "Challenged" in currentDaChallenge
        ? `Challenged:${currentDaChallenge.Challenged.challenge_asset_name}`
        : `Published:${currentDaChallenge.Published.terminal_commitment}`,
    readyAfterUnixTime.toString(),
  ].join("|");
  return {
    status: "candidate" as const,
    confirmedUTxO: {},
    firstBlockUTxO: {},
    blockHeader: {},
    firstBlockNode: {},
    isBlockProducer: true,
    readiness: {
      provenFraud: null,
      status,
      headerHash,
      reason:
        status === "ready"
          ? `header=${headerHash}`
          : status === "skipped_oldest_block_challenged"
            ? `header=${headerHash},current_da_challenge=Challenged`
            : `header=${headerHash},ready_after=${readyAfterUnixTime.toString()},now=${nowUnixTime.toString()}`,
      firstBlockOutRef,
      candidateIdentity,
      currentDaChallenge,
      validFromUnixTime: readyAfterUnixTime - 20_000,
      readyAfterUnixTime,
      nowUnixTime,
    },
  };
};

const noCandidate = {
  status: "no_candidate" as const,
  reason: "confirmed_state_link_empty",
};

type MergeRunOptions = {
  readonly journal?: "view" | "none";
  readonly fixture?: boolean;
  readonly recomputing?: boolean;
  readonly globals?: Globals;
};

const JournalWithView = Layer.succeed(IntentJournal, {
  ...Effect.runSync(
    Effect.provide(IntentJournal, IntentJournalWithoutFollower),
  ),
  openPlan: Effect.succeed(TEST_PLAN),
});

const mergeActionProgram = ({
  journal = "view",
  fixture = false,
  recomputing = false,
  globals,
}: MergeRunOptions = {}) => {
  const lucidService = lucidServiceStub({
    api: mainApiStub,
    mergeApi: mergeApiStub,
    submitSlotSnapshot: () =>
      Effect.succeed({
        source: "test",
        currentSlot: 2_000_000_000,
        observedAtMs: 0,
        slotLengthMs: 1_000,
      }),
    switchToOperatorsMergingWallet: Effect.sync(() => {
      switchToOperatorsMergingWalletMock();
    }),
  });

  return Effect.gen(function* () {
    if (recomputing)
      yield* Ref.update((yield* Globals).FOLLOWER_WRITE_GATE, (local) => ({
        ...local,
        epoch: "1",
        recomputing: true,
      }));
    const merge = mergeAction();
    return yield* fixture
      ? merge.pipe(Effect.provideService(FollowerWriteFixture, true))
      : merge;
  }).pipe(
    Effect.provide(
      journal === "view" ? JournalWithView : IntentJournalWithoutFollower,
    ),
    Effect.provideService(LucidService, lucidService),
    Effect.provideService(MidgardContracts, fakeContracts as never),
    globals === undefined
      ? Effect.provide(Globals.Default)
      : Effect.provideService(Globals, globals),
    Effect.provide(NodeConfig.layer),
  ) as Effect.Effect<MergeActionResult, unknown, never>;
};

const runMergeAction = (options: MergeRunOptions = {}) =>
  Effect.runPromise(mergeActionProgram(options));

const recordPermitAndMerge = (seen: (FollowerWritePermit | null)[]) =>
  Effect.gen(function* () {
    const permit = yield* Effect.serviceOption(FollowerWrite);
    seen.push(Option.getOrNull(permit));
    return {
      status: "merged" as const,
      count: 1,
      headerHash: "aa".repeat(28),
      txHash: "bb".repeat(32),
    };
  });

const resetMergeMocks = () => {
  slotAwareDueWorkRegistry.clearAll();
  for (const mock of [
    landedStateQueueSnapshotMock,
    isLandedStateQueueHeaderLiveMock,
    buildAndSubmitMergeTxMock,
    captureMergeLocalLedgerGateMock,
    fetchCanonicalMergeCandidateReadinessMock,
    switchToOperatorsMergingWalletMock,
  ])
    mock.mockReset();
  landedStateQueueSnapshotMock.mockImplementation(
    (_stateQueue: unknown, reason: StateQueueSnapshotReason) =>
      Effect.succeed(makeSnapshot(9, reason)),
  );
  isLandedStateQueueHeaderLiveMock.mockImplementation(() =>
    Effect.succeed(false),
  );
  fetchCanonicalMergeCandidateReadinessMock.mockImplementation(() =>
    Effect.succeed(makeCandidate("ready")),
  );
  captureMergeLocalLedgerGateMock.mockImplementation(() =>
    Effect.succeed({ status: "ready" as const }),
  );
};

describe("merge maturity semantic preflight", () => {
  beforeEach(resetMergeMocks);

  it("skips not-mature merges on mergeApi without touching main wallet", async () => {
    fetchCanonicalMergeCandidateReadinessMock.mockImplementation(() =>
      Effect.succeed(makeCandidate("skipped_oldest_block_not_mature")),
    );

    const result = await runMergeAction();

    expect(result).toMatchObject({
      status: "skipped_oldest_block_not_mature",
      readyAfterUnixTime: 1_700_000_030_000,
      nowUnixTime: 1_700_000_029_000,
    });
    expect(fetchCanonicalMergeCandidateReadinessMock).toHaveBeenCalledWith(
      mergeApiStub,
      expect.anything(),
      fakeContracts,
    );
    expect(buildAndSubmitMergeTxMock).not.toHaveBeenCalled();
    expect(landedStateQueueSnapshotMock).not.toHaveBeenCalled();
    expect(switchToOperatorsMergingWalletMock).not.toHaveBeenCalled();
  });

  it("skips DA-challenged candidates before calling the builder", async () => {
    fetchCanonicalMergeCandidateReadinessMock.mockImplementation(() =>
      Effect.succeed(makeCandidate("skipped_oldest_block_challenged")),
    );

    const result = await runMergeAction();

    expect(result).toMatchObject({
      status: "skipped_oldest_block_challenged",
      reason: expect.stringContaining("current_da_challenge="),
    });
    expect(buildAndSubmitMergeTxMock).not.toHaveBeenCalled();
    expect(landedStateQueueSnapshotMock).not.toHaveBeenCalled();
    expect(switchToOperatorsMergingWalletMock).not.toHaveBeenCalled();
  });

  it("returns no_queued_block directly when the root has no queued link", async () => {
    fetchCanonicalMergeCandidateReadinessMock.mockImplementation(() =>
      Effect.succeed(noCandidate),
    );

    const result = await runMergeAction();

    expect(result).toMatchObject({
      status: "no_queued_block",
      reason: "confirmed_state_link_empty",
      queueLength: 0,
    });
    expect(landedStateQueueSnapshotMock).not.toHaveBeenCalled();
    expect(buildAndSubmitMergeTxMock).not.toHaveBeenCalled();
    expect(switchToOperatorsMergingWalletMock).not.toHaveBeenCalled();
  });

  it("passes mergeApi and pre-fetched candidate to the builder once without wallet switches", async () => {
    const candidate = makeCandidate("ready");
    fetchCanonicalMergeCandidateReadinessMock.mockImplementation(() =>
      Effect.succeed(candidate),
    );
    buildAndSubmitMergeTxMock.mockImplementation(() =>
      Effect.succeed({
        status: "skipped_oldest_block_local_ledger_not_ready" as const,
        headerHash: "aa".repeat(28),
        reason: "local_submit_ledger_still_behind_after_wait",
        readyAfterUnixTime: 1_700_000_030_000,
        nowUnixTime: 1_700_000_030_000,
      }),
    );

    const result = await runMergeAction();

    expect(result).toMatchObject({
      status: "skipped_oldest_block_local_ledger_not_ready",
      reason: "local_submit_ledger_still_behind_after_wait",
    });
    expect(switchToOperatorsMergingWalletMock).not.toHaveBeenCalled();
    expect(fetchCanonicalMergeCandidateReadinessMock).toHaveBeenCalledTimes(1);
    expect(landedStateQueueSnapshotMock).not.toHaveBeenCalled();
    expect(buildAndSubmitMergeTxMock).toHaveBeenCalledTimes(1);
    expect(buildAndSubmitMergeTxMock).toHaveBeenCalledWith(
      mergeApiStub,
      expect.objectContaining({
        stateQueueAddress: "addr_test1statequeue",
        stateQueuePolicyId: "00".repeat(28),
      }),
      fakeContracts,
      expect.objectContaining({
        candidate,
        localLedgerGateReady: true,
      }),
    );
  });

  it("runs concurrently while L1_CONTROL_PLANE is held and an unconfirmed commit tx is in flight", async () => {
    const globals = await Effect.runPromise(
      Effect.provide(Globals, Globals.Default),
    );
    const holderEntered = Effect.runSync(Deferred.make<void>());
    const releaseHolder = Effect.runSync(Deferred.make<void>());
    const holdersDuringMerge: (string | null)[] = [];
    buildAndSubmitMergeTxMock.mockImplementation(() =>
      Effect.gen(function* () {
        const activity = yield* Ref.get(globals.L1_CONTROL_PLANE_ACTIVITY);
        holdersDuringMerge.push(activity.holder?.scope ?? null);
        return yield* recordPermitAndMerge([]);
      }),
    );

    const result = await Effect.runPromise(
      Effect.gen(function* () {
        yield* Ref.set(
          globals.UNCONFIRMED_SUBMITTED_BLOCK_TX_HASH,
          "cc".repeat(32),
        );
        const holder = yield* Effect.fork(
          withL1ControlPlane(
            globals,
            { scope: "block_commitment", maxHoldMs: 10_000 },
            Deferred.succeed(holderEntered, undefined).pipe(
              Effect.zipRight(Deferred.await(releaseHolder)),
            ),
          ),
        );
        yield* Deferred.await(holderEntered);
        const mergeOutcome = yield* mergeActionProgram({ globals });
        yield* Deferred.succeed(releaseHolder, undefined);
        yield* Fiber.join(holder);
        return mergeOutcome;
      }),
    );

    expect(result).toMatchObject({
      status: "merged",
      trigger: "mature",
      postMergeSnapshot: { reason: "post_merge" },
    });
    expect(holdersDuringMerge).toEqual(["block_commitment"]);
    expect(switchToOperatorsMergingWalletMock).not.toHaveBeenCalled();
  });

  it("serializes concurrent in-process mergeAction calls on MERGE_EXECUTION_LOCK", async () => {
    const globals = await Effect.runPromise(
      Effect.provide(Globals, Globals.Default),
    );
    const firstEntered = Effect.runSync(Deferred.make<void>());
    const releaseFirst = Effect.runSync(Deferred.make<void>());
    const events: string[] = [];
    let call = 0;
    buildAndSubmitMergeTxMock.mockImplementation(() => {
      const id = (call += 1);
      return Effect.gen(function* () {
        events.push(`enter:${id}`);
        if (id === 1) {
          yield* Deferred.succeed(firstEntered, undefined);
          yield* Deferred.await(releaseFirst);
        }
        events.push(`exit:${id}`);
        return {
          status: "skipped_oldest_block_not_mature" as const,
          headerHash: "aa".repeat(28),
          reason: "not_mature",
          readyAfterUnixTime: 1_700_000_030_000,
          nowUnixTime: 1_700_000_029_000,
        };
      });
    });

    await Effect.runPromise(
      Effect.gen(function* () {
        const f1 = yield* Effect.fork(mergeActionProgram({ globals }));
        yield* Deferred.await(firstEntered);
        const f2 = yield* Effect.fork(mergeActionProgram({ globals }));
        yield* Effect.yieldNow();
        expect(events).toEqual(["enter:1"]);
        yield* Deferred.succeed(releaseFirst, undefined);
        yield* Fiber.join(f1);
        yield* Fiber.join(f2);
      }),
    );
    expect(events).toEqual(["enter:1", "exit:1", "enter:2", "exit:2"]);
  });
});

describe("merge intent journal guard", () => {
  beforeEach(resetMergeMocks);

  it("refuses a merge before any L1 work when no intent journal can record it", async () => {
    const outcome = await Effect.runPromise(
      Effect.either(mergeActionProgram({ journal: "none" })),
    );

    const refusal = Either.isLeft(outcome) ? outcome.left : undefined;
    expect(refusal).toBeInstanceOf(MergeIntentJournalUnavailable);
    expect((refusal as MergeIntentJournalUnavailable).reason).toBe(
      INTENT_JOURNAL_NO_VIEW,
    );
    expect(fetchCanonicalMergeCandidateReadinessMock).not.toHaveBeenCalled();
    expect(buildAndSubmitMergeTxMock).not.toHaveBeenCalled();
  });

  it("lets only the model fixture run a merge without a journal view", async () => {
    buildAndSubmitMergeTxMock.mockImplementation(() =>
      recordPermitAndMerge([]),
    );

    expect(
      await runMergeAction({ journal: "none", fixture: true }),
    ).toMatchObject({ status: "merged", trigger: "mature" });
  });

  it("runs a merge under a journal view, with no follower write permit, while the driver recomputes", async () => {
    const seen: (FollowerWritePermit | null)[] = [];
    buildAndSubmitMergeTxMock.mockImplementation(() =>
      recordPermitAndMerge(seen),
    );

    const result = await runMergeAction({ recomputing: true });

    expect(result).toMatchObject({ status: "merged", trigger: "mature" });
    expect(seen).toEqual([null]);
  });

  it("never acquires L1_CONTROL_PLANE before, during, or after merge landing", async () => {
    const holders: (string | null)[] = [];
    const recordHolder = Effect.flatMap(Globals, (globals) =>
      Ref.get(globals.L1_CONTROL_PLANE_ACTIVITY),
    ).pipe(Effect.map(({ holder }) => holders.push(holder?.scope ?? null)));
    buildAndSubmitMergeTxMock.mockImplementation(() =>
      Effect.zipRight(recordHolder, recordPermitAndMerge([])),
    );
    landedStateQueueSnapshotMock.mockImplementation(
      (_stateQueue: unknown, reason: StateQueueSnapshotReason) =>
        Effect.zipRight(recordHolder, Effect.succeed(makeSnapshot(9, reason))),
    );

    expect(await runMergeAction()).toMatchObject({
      status: "merged",
      postMergeSnapshot: { reason: "post_merge" },
    });
    expect(holders).toEqual([null, null]);
  });

  describe("after a landing wait that failed", () => {
    const submittedHeader = "aa".repeat(28);
    const submittedTx = "bb".repeat(32);
    const budgetMs = LANDED_QUEUE_VISIBILITY_BUDGET_MS;
    const skippedWhileLanding = {
      status: "skipped_merge_landing_pending",
      reason: `awaiting_landing_tx=${submittedTx}`,
      headerHash: submittedHeader,
    };
    let nowMs = 1_000_000;
    let monotonicClock: { mockRestore: () => void } | undefined;
    beforeEach(() => {
      nowMs = 1_000_000;
      monotonicClock = vi
        .spyOn(performance, "now")
        .mockImplementation(() => nowMs);
    });
    afterEach(() => monotonicClock?.mockRestore());

    const scheduledTicks = async ({
      waitMs = 0,
      duringWait,
    }: {
      waitMs?: number;
      duringWait?: () => Promise<void>;
    } = {}) => {
      const globals = await Effect.runPromise(
        Effect.provide(Globals, Globals.Default),
      );
      buildAndSubmitMergeTxMock.mockImplementation(() =>
        recordPermitAndMerge([]),
      );
      let landed = false;
      let hook = duringWait;
      landedStateQueueSnapshotMock.mockImplementation(
        (_stateQueue: unknown, reason: StateQueueSnapshotReason) => {
          if (reason !== "post_merge" || landed)
            return Effect.succeed(makeSnapshot(9, reason));
          nowMs += waitMs;
          const during = hook;
          hook = undefined;
          return Effect.promise(async () => during?.()).pipe(
            Effect.zipRight(
              Effect.fail(
                new SDKStateQueue.StateQueueError({
                  message: "The landed queue never showed the merge",
                  cause: submittedHeader,
                }),
              ),
            ),
          );
        },
      );
      const warnings: string[] = [];
      const recordWarnings = Logger.add(
        Logger.make(({ logLevel, message }) => {
          if (logLevel === LogLevel.Warning) warnings.push(String(message));
        }),
      );
      return {
        tick: () =>
          Effect.runPromise(
            Effect.either(mergeActionProgram({ globals })).pipe(
              Effect.provide(recordWarnings),
            ),
          ),
        /** The follower's landed queue shows these headers. */
        queueShows: (headerHashes: readonly string[]) =>
          isLandedStateQueueHeaderLiveMock.mockImplementation(
            (headerHash: string) =>
              Effect.succeed(headerHashes.includes(headerHash)),
          ),
        land: () => {
          landed = true;
        },
        warnings,
      };
    };
    const expectTimedOut = (result: Either.Either<unknown, unknown>) =>
      expect(Either.isLeft(result) && result.left).toBeInstanceOf(
        SDKStateQueue.StateQueueError,
      );
    const expectSkipped = (result: Either.Either<unknown, unknown>) =>
      expect(Either.isRight(result) && result.right).toEqual(
        skippedWhileLanding,
      );
    const expectMerged = (result: Either.Either<unknown, unknown>) =>
      expect(Either.isRight(result) && result.right).toMatchObject({
        status: "merged",
      });

    it("skips scheduled merges while its merge's header is still queued, then merges once the queue advances", async () => {
      const { tick, queueShows, land } = await scheduledTicks();

      expectTimedOut(await tick());
      expect(buildAndSubmitMergeTxMock).toHaveBeenCalledTimes(1);

      queueShows([submittedHeader]);
      expectSkipped(await tick());
      expect(buildAndSubmitMergeTxMock).toHaveBeenCalledTimes(1);

      queueShows(["cc".repeat(28)]);
      land();
      expectMerged(await tick());
      expect(buildAndSubmitMergeTxMock).toHaveBeenCalledTimes(2);
    });

    it("merges again once its merge's header stayed queued for a whole landing-wait budget", async () => {
      const { tick, queueShows, land, warnings } = await scheduledTicks();
      queueShows([submittedHeader]);

      expectTimedOut(await tick());
      for (const elapsedMs of [0, budgetMs - 1]) {
        nowMs = 1_000_000 + elapsedMs;
        expectSkipped(await tick());
      }
      expect(buildAndSubmitMergeTxMock).toHaveBeenCalledTimes(1);

      nowMs = 1_000_000 + budgetMs;
      land();
      expectMerged(await tick());
      expect(buildAndSubmitMergeTxMock).toHaveBeenCalledTimes(2);
      expect(warnings).toEqual([
        expect.stringMatching(
          new RegExp(`did not land within its budget.*tx=${submittedTx}`),
        ),
      ]);
    });

    it("counts the budget from when a timed-out landing wait failed, not from the submission", async () => {
      const duringWait: Either.Either<unknown, unknown>[] = [];
      const { tick, queueShows, land } = await scheduledTicks({
        waitMs: budgetMs,
        duringWait: async () => {
          duringWait.push(await tick());
        },
      });
      queueShows([submittedHeader]);

      expectTimedOut(await tick());
      const failedAtMs = nowMs;
      expectSkipped(await tick());
      nowMs = failedAtMs + budgetMs - 1;
      expectSkipped(await tick());
      expect(buildAndSubmitMergeTxMock).toHaveBeenCalledTimes(1);
      expect(duringWait).toHaveLength(1);
      expectSkipped(duringWait[0]!);

      nowMs = failedAtMs + budgetMs;
      land();
      expectMerged(await tick());
      expect(buildAndSubmitMergeTxMock).toHaveBeenCalledTimes(2);
    });

    it("clears the record without a warning when the queue advances after the wait failed", async () => {
      const { tick, queueShows, land, warnings } = await scheduledTicks();
      queueShows([submittedHeader]);
      expectTimedOut(await tick());

      nowMs += budgetMs * 2;
      queueShows(["cc".repeat(28)]);
      land();
      expectMerged(await tick());
      expect(buildAndSubmitMergeTxMock).toHaveBeenCalledTimes(2);
      expect(warnings).toEqual([]);
    });
  });

  it("keeps a builder failure's own type", async () => {
    buildAndSubmitMergeTxMock.mockImplementation(() =>
      Effect.fail(new Error("submit refused by the ledger")),
    );

    const outcome = await Effect.runPromise(
      Effect.either(mergeActionProgram()),
    );

    expect(Either.isLeft(outcome) && outcome.left).toEqual(
      new Error("submit refused by the ledger"),
    );
  });
});
