/**
 * A validation batch that fails, on a real database through the production
 * queue processor: the txs it took go back to the pending pool unjudged, so
 * a later drain accepts them. The failure is the database refusing the
 * batch's accept write to the mempool.
 */
import { SqlClient } from "@effect/sql";
import { Emulator, generateSeedPhrase, Lucid } from "@lucid-evolution/lucid";
import { Effect, Exit } from "effect";
import { afterEach, beforeAll, expect, it } from "vitest";

import { txQueueProcessorDrainOnce } from "../src/fibers/tx-queue-processor.tx-queue-processor-drain-once.js";
import {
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

/** Makes every insert into the mempool table fail, or succeed again. */
const refuseMempoolInserts = (refuse: boolean) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    if (!refuse) {
      yield* sql`DROP TRIGGER IF EXISTS refuse_mempool_insert ON mempool`;
      return;
    }
    yield* sql.unsafe(`
      CREATE OR REPLACE FUNCTION refuse_mempool_insert() RETURNS trigger
      LANGUAGE plpgsql AS $$
      BEGIN RAISE EXCEPTION 'injected mempool write failure'; END $$`);
    yield* sql`CREATE TRIGGER refuse_mempool_insert BEFORE INSERT ON mempool
      FOR EACH ROW EXECUTE FUNCTION refuse_mempool_insert()`;
  });

afterEach(async () => {
  await node?.close();
  node = undefined;
});

it("gives a failed batch back to the pool, and the next drain accepts it", async () => {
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

  await node.run(refuseMempoolInserts(true));
  const failed = await node.run(Effect.exit(txQueueProcessorDrainOnce()));
  expect(Exit.isFailure(failed)).toBe(true);
  // Unjudged: still pending, with no verdict stored.
  expect(await node.admissions()).toMatchObject([
    { tx_id: transfer.txId, status: "queued", submit_source: "native" },
  ]);
  expect(await node.mempool()).toEqual([]);

  await node.run(refuseMempoolInserts(false));
  await node.drain();
  expect(await node.admissions()).toMatchObject([
    { tx_id: transfer.txId, status: "accepted", submit_source: "native" },
  ]);
});
