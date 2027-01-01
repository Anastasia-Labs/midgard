/**
 * A validation batch that fails, on a real database through the production
 * queue processor: the txs it took go back to the pending pool unjudged, so
 * a later drain accepts them. The failure is the database refusing the
 * batch's accept write to the mempool.
 */
import { SqlClient } from "@effect/sql";
import { Emulator, generateSeedPhrase, Lucid } from "@lucid-evolution/lucid";
import { Deferred, Effect, Exit, Fiber } from "effect";
import { afterEach, beforeAll, expect, it } from "vitest";

import { MempoolLedgerDB, MempoolTxDeltasDB } from "../src/database/index.js";
import { formatDatabaseError } from "../src/database/utils/common.js";
import {
  drainPendingPoolOnStop,
  txQueueProcessorDrainOnce,
} from "../src/fibers/tx-queue-processor.tx-queue-processor-drain-once.js";
import { MempoolLedgerCache } from "../src/services/mempool-ledger-cache.mempool-ledger-cache-service.js";
import { PendingPool } from "../src/services/pending-pool.js";
import {
  buildChain,
  buildTransfer,
  l2Output,
  operatorFromSeed,
  type PeerNode,
  startShardNode,
  submitTx,
} from "./helpers/l2-peer-node.js";

const operator = operatorFromSeed(generateSeedPhrase());
const user = operatorFromSeed(generateSeedPhrase());
const funding = l2Output(user, 0x31, 50_000_000n);

let lucid: Awaited<ReturnType<typeof Lucid>>;
let node: PeerNode | undefined;

beforeAll(async () => {
  lucid = await Lucid(new Emulator([]), "Custom");
});

const admissionTables = ["mempool", "mempool_tx_deltas"] as const;
const refuseMempoolInserts = (
  refuse: boolean,
  table: (typeof admissionTables)[number] = "mempool",
) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    if (!refuse) {
      yield* sql`DROP TRIGGER IF EXISTS refuse_mempool_insert ON ${sql(table)}`;
      return;
    }
    yield* sql.unsafe(`
      CREATE OR REPLACE FUNCTION refuse_mempool_insert() RETURNS trigger
      LANGUAGE plpgsql AS $$
      BEGIN RAISE EXCEPTION 'injected % write failure', TG_TABLE_NAME; END $$`);
    yield* sql`CREATE TRIGGER refuse_mempool_insert BEFORE INSERT ON ${sql(table)}
      FOR EACH ROW EXECUTE FUNCTION refuse_mempool_insert()`;
  });

afterEach(async () => {
  await node?.close();
  node = undefined;
});

it.each(admissionTables)(
  "gives the batch back when %s refuses a write and accepts it on retry",
  async (table) => {
    node = await startShardNode({
      operator,
      activeOperators: [operator.keyHash],
      lucid,
      config: {
        VALIDATION_RETRY_BACKOFF_BASE_MS: 1,
        VALIDATION_RETRY_BACKOFF_MAX_MS: 1,
      },
    });
    await node.seedLedger([funding]);
    const transfer = await buildTransfer(
      user,
      [funding],
      10_000_000n,
      node.config,
    );
    expect((await submitTx(node.url, transfer.txCbor)).status).toBe(202);

    const deltas = MempoolTxDeltasDB.retrieveWithMaterial([transfer.txId]);
    await node.run(refuseMempoolInserts(true, table));
    try {
      const error = await node.run(Effect.flip(txQueueProcessorDrainOnce()));
      expect(formatDatabaseError(error)).toContain(
        `injected ${table} write failure`,
      );
      expect(await node.admissions()).toMatchObject([
        { tx_id: transfer.txId, status: "queued", submit_source: "native" },
      ]);
      expect(await node.mempool()).toEqual([]);
      expect((await node.run(deltas)).size).toBe(0);
      expect(
        (await node.run(MempoolLedgerDB.retrieveSpendable)).map(
          (entry) => entry.outref,
        ),
      ).toEqual([funding.outrefCbor]);
    } finally {
      await node.run(refuseMempoolInserts(false, table));
    }

    await node.drain();
    expect(await node.admissions()).toMatchObject([
      { tx_id: transfer.txId, status: "accepted", submit_source: "native" },
    ]);
    expect(
      (await node.run(deltas)).get(transfer.txIdHex)?.material,
    ).toBeDefined();
  },
);

const buildFundedChain = () =>
  buildChain(
    async () => {
      const scratch = await startShardNode({
        operator,
        activeOperators: [operator.keyHash],
        lucid,
      });
      await scratch.seedLedger([funding]);
      return scratch;
    },
    user,
    funding,
  );

const acceptedTxIdHexes = async (target: PeerNode) => {
  const rows = await target.run(
    Effect.flatMap(
      SqlClient.SqlClient,
      (sql) =>
        sql<{
          readonly tx_id: Buffer;
        }>`SELECT tx_id FROM mempool ORDER BY accept_seq ASC`,
    ),
  );
  return rows.map((row) => row.tx_id.toString("hex"));
};

it("never validates a queued chained child before a parent batch fenced by ValidationPipelineEpochError, and retries the parent immediately after recovery", async () => {
  const { parent, child } = await buildFundedChain();
  // 60s retry backoff ensures any non-immediate give-back would stall the
  // immediate post-recovery drain (or previously let `child` overtake `parent`).
  node = await startShardNode({
    operator,
    activeOperators: [operator.keyHash],
    lucid,
    config: {
      VALIDATION_BATCH_SIZE: 1,
      VALIDATION_MIN_BATCH: 1,
      VALIDATION_BATCH_HARD_CAP: 1,
      VALIDATION_RETRY_BACKOFF_BASE_MS: 60_000,
      VALIDATION_RETRY_BACKOFF_MAX_MS: 60_000,
    },
  });
  await node.seedLedger([funding]);
  await node.run(
    Effect.flatMap(MempoolLedgerCache, (cache) =>
      cache.withPhaseBLock(cache.currentState),
    ),
  );

  expect((await submitTx(node.url, parent.txCbor)).status).toBe(202);

  // Hold the Phase B lock so Batch 1 claims `parent` and pauses before
  // `runDecision`, then enqueue `child` and retire the canonical epoch.
  const lockHeld = await node.run(Deferred.make<void>());
  const releaseLock = await node.run(Deferred.make<void>());
  const holder = await node.run(
    Effect.forkDaemon(
      Effect.flatMap(MempoolLedgerCache, (cache) =>
        cache.withPhaseBLock(
          Deferred.succeed(lockHeld, undefined).pipe(
            Effect.zipRight(Deferred.await(releaseLock)),
          ),
        ),
      ),
    ),
  );
  await node.run(Deferred.await(lockHeld));

  const batch1Fiber = await node.run(
    Effect.forkDaemon(Effect.exit(txQueueProcessorDrainOnce())),
  );
  // Wait until Batch 1 has taken `parent` (`validating`).
  await node.run(
    Effect.gen(function* () {
      const pool = yield* PendingPool;
      while (pool.statusOf(parent.txId)?.status !== "validating") {
        yield* Effect.sleep("5 millis");
      }
    }),
  );

  // Enqueue Batch 2 (`child`) into `PendingPool`'s `queue[]` while Batch 1 is in flight.
  expect((await submitTx(node.url, child.txCbor)).status).toBe(202);

  // Retire the canonical epoch while Batch 1 is active, then release the Phase B lock.
  const recovery = await node.run(
    Effect.flatMap(MempoolLedgerCache, (cache) => cache.retireCanonicalEpoch),
  );
  await node.run(Deferred.succeed(releaseLock, undefined));
  await node.run(Fiber.join(holder));

  const batch1Exit = await node.run(Fiber.join(batch1Fiber));
  expect(Exit.isFailure(batch1Exit)).toBe(true);
  // `parent` returned to `PendingPool` unjudged; neither tx was rejected.
  expect(await node.admissions()).toMatchObject([
    { tx_id: parent.txId, status: "queued" },
    { tx_id: child.txId, status: "queued" },
  ]);

  // Complete recovery (~50ms later, far below the 60s backoff) and immediately drain.
  await node.run(recovery.runRecovery(Effect.void, Effect.void));
  await node.run(txQueueProcessorDrainOnce());

  const rejections = await node.run(
    Effect.flatMap(
      SqlClient.SqlClient,
      (sql) => sql`SELECT * FROM tx_rejections`,
    ),
  );
  expect(rejections).toEqual([]);
  expect(await acceptedTxIdHexes(node)).toEqual([
    parent.txIdHex,
    child.txIdHex,
  ]);
});

it("blocks a queued chained child behind a parent batch waiting on transient DB backoff", async () => {
  const { parent, child } = await buildFundedChain();
  node = await startShardNode({
    operator,
    activeOperators: [operator.keyHash],
    lucid,
    config: {
      VALIDATION_BATCH_SIZE: 1,
      VALIDATION_MIN_BATCH: 1,
      VALIDATION_BATCH_HARD_CAP: 1,
      VALIDATION_RETRY_BACKOFF_BASE_MS: 60_000,
      VALIDATION_RETRY_BACKOFF_MAX_MS: 60_000,
    },
  });
  await node.seedLedger([funding]);
  expect((await submitTx(node.url, parent.txCbor)).status).toBe(202);

  // Batch 1 fails with a real transient DB error -> 60s backoff in `returned[]`.
  await node.run(refuseMempoolInserts(true));
  const failed = await node.run(Effect.exit(txQueueProcessorDrainOnce()));
  expect(Exit.isFailure(failed)).toBe(true);
  await node.run(refuseMempoolInserts(false));

  // Admit chained child while parent is still backed off in `returned[]`.
  expect((await submitTx(node.url, child.txCbor)).status).toBe(202);

  // Draining before backoff expires must take nothing (never overtake `parent`).
  await node.run(txQueueProcessorDrainOnce());
  expect(await node.admissions()).toMatchObject([
    { tx_id: parent.txId, status: "queued" },
    { tx_id: child.txId, status: "queued" },
  ]);
  const rejections = await node.run(
    Effect.flatMap(
      SqlClient.SqlClient,
      (sql) => sql`SELECT * FROM tx_rejections`,
    ),
  );
  expect(rejections).toEqual([]);
});

it("drains queued txs cleanly on graceful stop and stops accepting new submissions", async () => {
  const { parent, child } = await buildFundedChain();
  node = await startShardNode({
    operator,
    activeOperators: [operator.keyHash],
    lucid,
  });
  await node.seedLedger([funding]);
  expect((await submitTx(node.url, parent.txCbor)).status).toBe(202);
  expect((await submitTx(node.url, child.txCbor)).status).toBe(202);

  await node.run(drainPendingPoolOnStop);
  expect(
    await node.run(Effect.map(PendingPool, (pool) => pool.isAccepting())),
  ).toBe(false);
  expect(
    await node.run(Effect.map(PendingPool, (pool) => pool.size().txs)),
  ).toBe(0);
  expect(await acceptedTxIdHexes(node)).toEqual([
    parent.txIdHex,
    child.txIdHex,
  ]);
  // Submissions after stop are refused with 503.
  const after = await submitTx(node.url, parent.txCbor);
  expect(after.status).toBe(503);
});
