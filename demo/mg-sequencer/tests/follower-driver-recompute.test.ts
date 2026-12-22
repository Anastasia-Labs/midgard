/**
 * The follower-change driver's write gate and recompute on the
 * node database:
 *
 * - a producer's write at a view the follower left, under an epoch a later
 *   recompute superseded, or while a recompute is pending, is refused by
 *   its named hold and runs nothing; retried at the view the driver applies
 *   next, it is admitted;
 * - the driver's recompute disposes of a live own journal that holds an
 *   orphaned deposit (a member whose admission left the chain) and, in the
 *   same run, removes that deposit with its working-ledger row, then opens
 *   the gate; an orphan a processed foreign landed block holds keeps the
 *   gate pending as `l1_events_orphan_recovery` (producers refused, retried,
 *   no failure) until it is no longer orphaned (one a landed own block holds
 *   does not: `own-block-event-orphaned.test.ts`);
 * - a failed startup preparation is the driver sink's named hold, the gate
 *   stays pending, and the next run prepares and opens it; nothing fails.
 *   The hold is retried on the driver's backoff only when the failure is
 *   transient (`isRetriedHold`); startup fails on one that is not
 *   (`follower-driver-recompute.startup-preparation.ts`).
 */
import "./follower-driver-recompute.clean-own-block-fast-path.js";
import "./follower-driver-recompute.startup-preparation.js";

import { createHash } from "node:crypto";

import {
  encodeOutRef,
  type FactStore,
  type OutRef,
} from "@al-ft/midgard-l1-follower";
import {
  eventProjection,
  eventsAt,
  eventTrackedSet,
  type ProjectedEvent,
} from "@al-ft/midgard-l1-follower/events";
import { SqlClient } from "@effect/sql";
import { Effect, Either, Ref } from "effect";
import { afterAll, afterEach, describe, expect, it, vi } from "vitest";

import { PendingBlockFinalizationsDB } from "../src/database/index.js";
import {
  EVENTS_ORPHAN_RECOVERY,
  type IngestionPlan,
} from "../src/l1-events/driver.js";
import { REBASE_REJECTIONS } from "../src/landed-blocks/rebase.js";
import { beginDriverRecompute } from "../src/services/follower-write-gate.driver.js";
import {
  DRIVER_RECOMPUTE_PENDING,
  FOLLOWER_VIEW_STALE,
  FollowerWrite,
  readFollowerWriteGate,
  runAtFollowerView,
  withFollowerWrite,
} from "../src/services/follower-write-gate.js";
import { followerWriteGateReasons } from "../src/services/follower-write-gate.local.js";
import type { PendingSoftFeed } from "../src/soft-feed/pending.js";
import {
  DRIVER_TEST_SLOT,
  holdOf,
  testDriverRecompute,
  testWrite,
} from "./helpers/driver-recompute.js";
import {
  FOLLOWER_GENERATION,
  modelSlotTime,
  reconcileOverDead,
  rewindFollowerKey,
  writeFollowerTip,
  writeFollowerView,
} from "./helpers/follower-view.js";
import {
  admissionTx,
  eventOrder,
  EVENTS_CONFIG,
  listOf,
} from "./helpers/l1-events-chain.js";
import {
  ChainDriver,
  storeOpener,
  testDatabases,
} from "./helpers/l1-events-store.js";
import { admitPending } from "./helpers/landed-blocks-sim.mempool.js";
import { insertOwnJournal } from "./helpers/landed-blocks-sim.own.js";
import { ownBlockStatuses } from "./helpers/own-block-facts.js";
import {
  BLOCK,
  freshNative,
  pendingTx,
  processOf,
  R1,
  root,
  run,
  seed,
} from "./landed-blocks-rebase.fixture.js";
import { resetApplicationTables } from "./utils.js";

const databases = testDatabases();
const opened: FactStore[] = [];
afterEach(async () => {
  await Promise.all(opened.splice(0).map((store) => store.close()));
});
afterAll(async () => {
  await databases.dropAll();
});

/** One deposit admitted on a simulated chain, as the follower's projection reads it. */
const projectedDeposit = async (): Promise<ProjectedEvent> => {
  const store = await storeOpener("sqlite", databases)(
    [eventProjection(EVENTS_CONFIG)],
    4,
  );
  opened.push(store);
  const chain = new ChainDriver(store, eventTrackedSet(EVENTS_CONFIG));
  await chain.init();
  const nonce: OutRef = { txHash: Buffer.alloc(32, 0xd5), index: 1 };
  await chain.forward([
    admissionTx(eventOrder("deposit", nonce, { inclusionTime: 1_000n }), 1),
  ]);
  const read = await eventsAt(store, listOf("deposit"), chain.tip.point);
  if (read.kind !== "ok" || read.value.length !== 1)
    throw new Error(JSON.stringify(read));
  return read.value[0]!;
};

describe("the follower write gate", () => {
  it("refuses a producer's write by name while its view or epoch is stale or a recompute is pending, and admits it retried", async () => {
    const globals = await processOf(freshNative());
    let at = { slot: DRIVER_TEST_SLOT, generation: FOLLOWER_GENERATION };
    let writes = 0;
    const write = Effect.either(
      withFollowerWrite(
        Effect.sync(() => {
          writes += 1;
        }),
      ),
    );
    await run(
      globals,
      Effect.gen(function* () {
        yield* resetApplicationTables;
        const recompute = yield* testDriverRecompute({
          plan: Effect.suspend(() =>
            writeFollowerView(at.slot, [], at.generation),
          ),
        });
        expect((yield* recompute.run("first view")).published).toBe(true);
        const permit = yield* runAtFollowerView(FollowerWrite);
        expect(permit.view).toMatchObject({ slot: DRIVER_TEST_SLOT });
        const asProducer = Effect.provideService(FollowerWrite, permit);
        expect(Either.isRight(yield* asProducer(write))).toBe(true);
        expect(writes).toBe(1);

        // The follower rewinds off the permit's view.
        const sql = yield* SqlClient.SqlClient;
        yield* sql`DELETE FROM l1_blocks WHERE slot = ${DRIVER_TEST_SLOT}`;
        at = {
          slot: DRIVER_TEST_SLOT - 10,
          generation: FOLLOWER_GENERATION + 1,
        };
        yield* writeFollowerTip(at.slot, at.generation);
        expect(holdOf(yield* asProducer(write))).toBe(FOLLOWER_VIEW_STALE);
        // A producer started now is permitted at the applied view only to
        // be refused at its write: the view is checked in the write's
        // own transaction.
        const late = yield* Effect.either(runAtFollowerView(write));
        expect(Either.isRight(late) && holdOf(late.right)).toBe(
          FOLLOWER_VIEW_STALE,
        );
        expect(writes).toBe(1);

        // Retried once the driver applied the follower's new view.
        expect((yield* recompute.run("the follower rewound")).published).toBe(
          true,
        );
        const retried = yield* runAtFollowerView(
          Effect.flatMap(FollowerWrite, (next) =>
            Effect.map(write, (result) => ({ next, result })),
          ),
        );
        expect(Either.isRight(retried.result)).toBe(true);
        expect(retried.next.view).toMatchObject({
          generation: FOLLOWER_GENERATION + 1,
          slot: DRIVER_TEST_SLOT - 10,
        });
        expect(writes).toBe(2);

        // A later recompute supersedes the retried permit's epoch.
        expect((yield* recompute.run("a later recompute")).published).toBe(
          true,
        );
        expect(
          holdOf(
            yield* Effect.provideService(write, FollowerWrite, retried.next),
          ),
        ).toBe(FOLLOWER_VIEW_STALE);

        // While a recompute is pending, no producer starts or writes.
        const current = yield* runAtFollowerView(FollowerWrite);
        yield* beginDriverRecompute(DRIVER_RECOMPUTE_PENDING, "test recompute");
        expect(
          holdOf(yield* Effect.provideService(write, FollowerWrite, current)),
        ).toBe(DRIVER_RECOMPUTE_PENDING);
        expect(holdOf(yield* Effect.either(runAtFollowerView(write)))).toBe(
          DRIVER_RECOMPUTE_PENDING,
        );
        expect(
          followerWriteGateReasons(yield* Ref.get(globals.FOLLOWER_WRITE_GATE)),
        ).toEqual([DRIVER_RECOMPUTE_PENDING]);
        expect(writes).toBe(2);
        expect((yield* recompute.run("the pending recompute")).published).toBe(
          true,
        );
        expect(Either.isRight(yield* runAtFollowerView(write))).toBe(true);
        expect(writes).toBe(3);
      }),
    );
  });
});

describe("the driver's recompute repairs orphans with the rebase", () => {
  const C = "c4".repeat(28);
  const ANCHOR = {
    hash: Buffer.alloc(32, 0xa7),
    height: DRIVER_TEST_SLOT - 1,
    slot: DRIVER_TEST_SLOT - 1,
  };

  /**
   * The rebase is due (processed foreign block BLOCK waits unapplied on the
   * frontier) and the follower admitted one deposit at the view. Its holder
   * is `"journal"`: own block C, built on BLOCK, names it as a member and
   * holds it by header; `"landed"`: BLOCK includes it; or `"none"`: it is
   * only in the working ledger. Then the follower rewinds past the deposit's admission, orphaning it (and taking C's
   * commit anchor, so C is dead).
   */
  const arrange = async (holder: "journal" | "landed" | "none") => {
    const deposit = await projectedDeposit();
    const eventId = Buffer.from(deposit.idCbor, "hex");
    const globals = await processOf(freshNative());
    await seed(globals, holder === "landed" ? { depositIds: [eventId] } : {});
    const view = { events: [deposit] as readonly ProjectedEvent[] };
    const plan = Effect.suspend(() =>
      writeFollowerView(DRIVER_TEST_SLOT, view.events),
    );
    await run(
      globals,
      testWrite(
        Effect.gen(function* () {
          const at: IngestionPlan = yield* plan;
          yield* reconcileOverDead(at, {
            network: "Preprod",
            slotToUnixTime: modelSlotTime,
            cutoffMs: modelSlotTime(DRIVER_TEST_SLOT),
          });
          const sql = yield* SqlClient.SqlClient;
          if (holder === "journal") {
            // C's commit anchor: a follower block above the deposit's, which
            // the rewind past the deposit takes with it.
            yield* sql`INSERT INTO l1_blocks (slot, hash, height, parent_hash, qualifying_tx_count)
              VALUES (${ANCHOR.slot}, ${ANCHOR.hash}, ${ANCHOR.height}, NULL, 0)`;
            yield* insertOwnJournal({
              headerHash: C,
              baseHeaderHash: BLOCK,
              baseUtxosRoot: R1,
              expectedUtxosRoot: root(0x12),
              spent: [],
              produced: [],
              txIds: [],
              at: new Date(1_000),
              anchor: ANCHOR,
            });
            yield* sql`UPDATE deposits_utxos SET status = 'projected',
              projected_header_hash = ${Buffer.from(C, "hex")}`;
            const payload = Buffer.from("orphan-member");
            yield* sql`INSERT INTO pending_block_finalization_deposits ${sql.insert(
              {
                header_hash: Buffer.from(C, "hex"),
                member_id: eventId,
                ordinal: 0,
                payload_cbor: payload,
                payload_sha256: createHash("sha256").update(payload).digest(),
                source_table: "deposits_utxos",
                source_id: eventId,
                source_time_stamp_tz: new Date(1_000),
                l1_event_key: Buffer.from(deposit.key, "hex"),
                l1_origin_outref: encodeOutRef(deposit.admission.outRef),
              } as never,
            )}`;
          }
          view.events = [];
          yield* rewindFollowerKey(deposit);
          if (holder === "journal")
            yield* sql`DELETE FROM l1_blocks WHERE slot = ${ANCHOR.slot}`;
        }),
      ),
    );
    const rows = () =>
      run(
        globals,
        Effect.gen(function* () {
          const sql = yield* SqlClient.SqlClient;
          const deposits = yield* sql<{
            status: string;
            projected: Buffer | null;
          }>`SELECT status::text AS status, projected_header_hash AS projected FROM deposits_utxos`;
          const working = yield* sql<{
            count: string;
          }>`SELECT count(*)::text AS count FROM mempool_ledger WHERE source_event_id IS NOT NULL`;
          const applied = yield* sql<{
            applied: boolean;
          }>`SELECT applied FROM node_landed_blocks`;
          return {
            deposits,
            working: Number(working[0]!.count),
            applied: applied.map((row) => row.applied),
            journal: (yield* ownBlockStatuses).get(C),
            dead: (yield* PendingBlockFinalizationsDB.deadJournals).causes.has(
              C,
            ),
            gate: yield* readFollowerWriteGate,
          };
        }),
      );
    return { globals, plan, deposit, view, rows };
  };

  it("removes the orphan a dead own journal holds, and its working-ledger row, in one run", async () => {
    const { globals, plan, rows } = await arrange("journal");
    const before = await rows();
    expect(before.deposits).toMatchObject([{ status: "projected" }]);
    expect(before.working).toBe(1);
    expect(before.applied).toEqual([false]);
    expect(before.journal).toBe(
      PendingBlockFinalizationsDB.OwnBlockStatus.Unlanded,
    );
    expect(before.dead).toBe(true);
    const outcome = await run(
      globals,
      Effect.flatMap(testDriverRecompute({ plan }), (recompute) =>
        recompute.run("first view"),
      ),
    );
    expect(outcome).toMatchObject({ published: true, hold: undefined });
    const after = await rows();
    expect(after.applied).toEqual([true]);
    expect(after.journal).toBe(
      PendingBlockFinalizationsDB.OwnBlockStatus.Unlanded,
    );
    expect(after.dead).toBe(true);
    expect(after.deposits).toEqual([]);
    expect(after.working).toBe(0);
    expect(after.gate.pending).toBeUndefined();
    expect(after.gate.applied).toMatchObject({ slot: DRIVER_TEST_SLOT });
  });

  it("announces a pending transaction refused because its unheld deposit left the chain", async () => {
    const { globals, plan, rows } = await arrange("none");
    const [deposited] = await run(
      globals,
      Effect.flatMap(
        SqlClient.SqlClient,
        (sql) => sql<{ outref: Buffer }>`SELECT outref FROM mempool_ledger
          WHERE source_event_id IS NOT NULL`,
      ),
    );
    const spend = pendingTx("orphan-spend", [deposited!.outref], 1);
    await run(globals, admitPending([spend]));
    const rebase = vi.fn();
    await run(
      globals,
      Ref.set(globals.SOFT_FEED_PUBLISHER, {
        rebase,
      } as Partial<PendingSoftFeed> as PendingSoftFeed),
    );
    await run(
      globals,
      Effect.flatMap(testDriverRecompute({ plan }), (recompute) =>
        recompute.run("first view"),
      ),
    );
    expect((await rows()).deposits).toEqual([]);
    expect(rebase.mock.calls).toEqual([
      [BLOCK, { dropped: [{ txId: spend.id, ...REBASE_REJECTIONS.direct }] }],
    ]);
  });

  it("holds the gate by name while a foreign landed block holds an orphan, and opens it once the admission returns", async () => {
    const { globals, plan, deposit, view, rows } = await arrange("landed");
    let writes = 0;
    const write = Effect.either(
      withFollowerWrite(
        Effect.sync(() => {
          writes += 1;
        }),
      ),
    );
    await run(
      globals,
      Effect.gen(function* () {
        const recompute = yield* testDriverRecompute({ plan });
        const first = yield* recompute.run("first view");
        expect(first).toMatchObject({
          published: false,
          hold: { reason: EVENTS_ORPHAN_RECOVERY },
        });
        // The hold names the header and why the node waits on it.
        expect(first.hold?.detail).toMatch(
          new RegExp(`^foreign landed block ${BLOCK} \\(1\\) .*fault-provable`),
        );
        expect(holdOf(yield* Effect.either(runAtFollowerView(write)))).toBe(
          DRIVER_RECOMPUTE_PENDING,
        );
        // Retried, it holds again; nothing fails.
        expect((yield* recompute.run("retry")).hold?.reason).toBe(
          EVENTS_ORPHAN_RECOVERY,
        );
        expect(writes).toBe(0);
      }),
    );
    const during = await rows();
    expect(during.applied).toEqual([true]);
    expect(during.deposits).toMatchObject([
      { projected: Buffer.from(BLOCK, "hex") },
    ]);
    expect(during.gate.pending?.reason).toBe(EVENTS_ORPHAN_RECOVERY);

    // The follower re-admits the deposit (the rewind reverted).
    view.events = [deposit];
    await run(
      globals,
      Effect.gen(function* () {
        const recompute = yield* testDriverRecompute({ plan });
        expect(yield* recompute.run("the admission returned")).toMatchObject({
          published: true,
          hold: undefined,
        });
        expect(Either.isRight(yield* runAtFollowerView(write))).toBe(true);
      }),
    );
    const after = await rows();
    expect(after.deposits).toHaveLength(1);
    expect(after.gate.pending).toBeUndefined();
    expect(writes).toBe(1);
  });
});
