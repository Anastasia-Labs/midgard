import { createHash } from "node:crypto";

import * as SDK from "@al-ft/midgard-sdk/core";
import { SqlClient } from "@effect/sql";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { Effect, Logger } from "effect";

import schemaSql from "../src/database/schema.sql";
import { NodeConfig } from "../src/services/config.make-config.js";
import { Database } from "../src/services/database.js";
import { FollowerWriteFixture } from "../src/services/follower-write-gate.js";
import { PendingPoolLive } from "../src/services/pending-pool.js";
import { testDatabaseName } from "./test-env.js";

export const provideDatabaseLayers = <A, E, R>(eff: Effect.Effect<A, E, R>) =>
  eff.pipe(
    Effect.provideService(FollowerWriteFixture, true),
    Effect.provide(PendingPoolLive),
    Effect.provide(Database.layer),
    Effect.provide(NodeConfig.layer),
  );

/**
 * The schema's INSERT statements are the rows a new database always contains
 * (e.g. the `node_follower_write_gate` singleton). A reset replays only these,
 * without re-running the DDL. A seed row must therefore be a plain
 * `INSERT INTO ...;` statement. Dollar-quoted bodies are skipped, so an INSERT
 * inside a trigger or function body is never replayed.
 */
const SEED_INSERT_STATEMENT = /^\s*INSERT\s+INTO\b[^;]*;/gim;
const DOLLAR_QUOTED_BODY = /\$([A-Za-z_][A-Za-z0-9_]*)?\$[\s\S]*?\$\1\$/g;

const seedRowsSql: readonly string[] =
  schemaSql.replace(DOLLAR_QUOTED_BODY, "").match(SEED_INSERT_STATEMENT) ?? [];

/**
 * The tables a reset keeps, each with why. Every other table in the test
 * database's schemas is emptied, so a table a schema (node or follower)
 * adds is reset without editing this list.
 */
export const RESET_KEPT_TABLES: ReadonlyMap<string, string> = new Map([
  [
    "node_schema",
    "the checksum of the schema text that created the database, checked on every open",
  ],
  [
    "l1_follower_schemas",
    "the follower store's schema checksums, one per namespace, checked on every open",
  ],
  [
    "l1_follower_tables",
    "the follower's catalog of the tables its schemas declared; the follower's own reset reads it",
  ],
  [
    "l1_follower_writer",
    "the follower's writer-fence singleton (epoch, next generation), seeded with its schema; a store without the row refuses to open, and generations only ever rise",
  ],
]);

/**
 * Returns the test database to its new contents: every table in
 * its schemas except `RESET_KEPT_TABLES` is emptied in one TRUNCATE
 * (identities restarted), and the schema's seed rows (the
 * `node_follower_write_gate` singleton) are restored, in one transaction.
 * The tables are read from the catalog, not listed, so no table can be left
 * holding another file's chain: the fork pool runs every file of a worker
 * on that worker's database.
 */
export const resetApplicationTables = Effect.gen(function* () {
  const sql = yield* SqlClient.SqlClient;
  const database = yield* sql<{
    name: string;
  }>`SELECT current_database() AS name`;
  if (database[0]?.name !== testDatabaseName()) {
    return yield* Effect.dieMessage(
      "Refusing application reset outside this invocation's disposable test shard",
    );
  }
  yield* sql.withTransaction(
    Effect.gen(function* () {
      const tables = yield* sql<{
        schema: string;
        name: string;
      }>`SELECT schemaname AS schema, tablename AS name FROM pg_tables
        WHERE schemaname <> 'information_schema' AND left(schemaname, 3) <> 'pg_'
        ORDER BY schemaname, tablename`;
      const emptied = tables.filter(({ name }) => !RESET_KEPT_TABLES.has(name));
      if (emptied.length > 0)
        yield* sql.unsafe(
          `TRUNCATE TABLE ${emptied
            .map(({ schema, name }) => `"${schema}"."${name}"`)
            .join(", ")} RESTART IDENTITY CASCADE`,
        );
      for (const seedRow of seedRowsSql) {
        yield* sql.unsafe(seedRow);
      }
    }),
  );
});

export const runOnResetDatabase = <A, E, R>(effect: Effect.Effect<A, E, R>) =>
  Effect.runPromise(
    provideDatabaseLayers(
      Effect.gen(function* () {
        yield* resetApplicationTables;
        // Never leave a seeded active lease behind for a later file on
        // this shard to find busy.
        return yield* effect.pipe(
          Effect.ensuring(Effect.orDie(resetApplicationTables)),
        );
      }),
    ) as Effect.Effect<A, unknown, never>,
  );

export const collectLogs = <A, E, R>(effect: Effect.Effect<A, E, R>) =>
  Effect.gen(function* () {
    const logs: string[] = [];
    const value = yield* effect.pipe(
      Effect.provide(
        Logger.replace(
          Logger.defaultLogger,
          Logger.make(({ message }) => {
            logs.push(
              (Array.isArray(message) ? message : [message])
                .map(String)
                .join(" "),
            );
          }),
        ),
      ),
    );
    return { value, logs };
  });

export const deterministicFixtureBytes = (
  label: string,
  length: number,
): Buffer => {
  const chunks: Buffer[] = [];
  let bytesGenerated = 0;
  for (let counter = 0; bytesGenerated < length; counter += 1) {
    const chunk = createHash("sha256")
      .update("midgard-node-test-fixture")
      .update("\0")
      .update(label)
      .update("\0")
      .update(counter.toString())
      .digest();
    chunks.push(chunk);
    bytesGenerated += chunk.length;
  }
  return Buffer.concat(chunks).subarray(0, length);
};

export const deterministicFixtureTxHash = (label: string): Buffer =>
  deterministicFixtureBytes(`tx-hash:${label}`, 32);

export const deterministicFixtureOutputReference = (
  label: string,
  outputIndex: number | bigint = 0n,
): SDK.OutputReference => ({
  transactionId: deterministicFixtureTxHash(
    `output-reference:${label}`,
  ).toString("hex"),
  outputIndex: BigInt(outputIndex),
});

export const deterministicFixtureOutputReferenceId = (
  label: string,
  outputIndex: number | bigint = 0n,
): Buffer =>
  Buffer.from(
    LucidData.to(
      deterministicFixtureOutputReference(label, outputIndex),
      SDK.OutputReference,
    ),
    "hex",
  );
