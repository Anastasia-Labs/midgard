/**
 * The DA blocks the node holds, by header: each block's manifest
 * (`node_block_manifests`) and the blobs it names
 * (`node_block_manifest_blobs`). A block this node sealed is `own`; one it
 * fetched from another operator is `fetched`. A block's blob rows are
 * written with its manifest, from the manifest's own list, in one
 * transaction, so the two never disagree.
 *
 * `sealedBlockStore` is the DA client's sealed-block store over these
 * tables.
 */
import { decodeDaBlockManifest } from "@al-ft/midgard-core/da-messages";
import type { DaSealedBlockStore } from "@al-ft/midgard-da/blob-client";
import * as SDK from "@al-ft/midgard-sdk/core";
import { SqlClient } from "@effect/sql";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { type Context, Effect } from "effect";

import type { Database } from "../services/database.js";
import {
  OwnBlockStatus,
  ownBlockStatusSql,
} from "./pendingBlockFinalizations.status-sql.js";
import { DatabaseError, sqlErrorToDatabaseError } from "./utils/common.js";
import { byteaArray } from "./utils/statement-size.js";

export const tableName = "node_block_manifests";

export const Origin = {
  Own: "own",
  Fetched: "fetched",
} as const;

export type Origin = (typeof Origin)[keyof typeof Origin];

const bufferOf = (bytes: Uint8Array): Buffer =>
  Buffer.from(bytes.buffer, bytes.byteOffset, bytes.byteLength);

/** The manifest stored for `headerHash`, whatever its origin. */
export const get = (headerHash: Uint8Array) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const [row] = yield* sql<{ manifest: Buffer }>`SELECT manifest
      FROM node_block_manifests WHERE header_hash = ${bufferOf(headerHash)}`;
    return row?.manifest;
  }).pipe(
    sqlErrorToDatabaseError(tableName, "Failed to read a block manifest"),
  );

/**
 * Stores the manifest of a block this node sealed or fetched, with the blobs it names.
 * Storing a header's manifest again is a no-op; a different manifest for a
 * stored header is refused.
 */
export const put = (
  headerHash: Uint8Array,
  manifest: Uint8Array,
  blockTime: Date,
  origin: Origin,
) =>
  Effect.gen(function* () {
    const header = bufferOf(headerHash);
    const bytes = bufferOf(manifest);
    const blobIds = yield* Effect.try({
      try: () => decodeDaBlockManifest(bytes).blobs.map((ref) => ref.blobId),
      catch: (cause) =>
        new DatabaseError({
          table: tableName,
          message: "Refusing a block manifest that does not decode",
          cause,
        }),
    });
    const sql = yield* SqlClient.SqlClient;
    yield* sql.withTransaction(
      Effect.gen(function* () {
        const inserted = yield* sql`INSERT INTO node_block_manifests
            (header_hash, manifest, block_time, origin)
          VALUES (${header}, ${bytes}, ${blockTime}, ${origin})
          ON CONFLICT (header_hash) DO NOTHING RETURNING header_hash`;
        if (inserted.length === 0) {
          const stored = yield* get(header);
          if (stored?.equals(bytes) === true) return;
          return yield* new DatabaseError({
            table: tableName,
            message: "Refusing a different manifest for a stored block",
            cause: `header_hash=${header.toString("hex")}`,
          });
        }
        yield* sql`INSERT INTO node_block_manifest_blobs
            (header_hash, position, blob_id)
          SELECT ${header}, listed.ordinal - 1, listed.blob_id
          FROM unnest(${byteaArray(sql, blobIds)}::bytea[])
            WITH ORDINALITY AS listed(blob_id, ordinal)`;
      }),
    );
  }).pipe(
    sqlErrorToDatabaseError(tableName, "Failed to store a block manifest"),
  );

/** The manifests of the blocks this node sealed whose derived status is
 * unlanded: never landed, or taken off the chain by a rollback. */
export const unlanded = Effect.gen(function* () {
  const sql = yield* SqlClient.SqlClient;
  const rows = yield* sql<{ manifest: Buffer }>`SELECT held.manifest
    FROM node_block_manifests held
    WHERE held.origin = ${Origin.Own}
      AND ${ownBlockStatusSql(sql, "held")} = ${OwnBlockStatus.Unlanded}
    ORDER BY held.header_hash`;
  return rows.map((row) => row.manifest);
}).pipe(
  sqlErrorToDatabaseError(tableName, "Failed to read the unlanded manifests"),
);

/** Those of `blobIds` that some stored manifest names, in the order asked. */
export const named = (blobIds: readonly Uint8Array[]) =>
  Effect.gen(function* () {
    if (blobIds.length === 0) return [];
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<{ blob_id: Buffer }>`SELECT asked.blob_id
      FROM unnest(${byteaArray(sql, blobIds)}::bytea[])
        WITH ORDINALITY AS asked(blob_id, ordinal)
      WHERE EXISTS (SELECT 1 FROM node_block_manifest_blobs listed
        WHERE listed.blob_id = asked.blob_id)
      ORDER BY asked.ordinal`;
    return rows.map((row) => row.blob_id);
  }).pipe(
    sqlErrorToDatabaseError(tableName, "Failed to read the named blob ids"),
  );

/**
 * The DA client's sealed-block store, run on the database of `services`: a
 * worker thread passes the services it built over its own connection pool,
 * as the commit worker does.
 */
export const sealedBlockStore = (
  services: Context.Context<Database>,
  slotToUnixTime: (slot: number) => number,
): DaSealedBlockStore => {
  const run = <A>(effect: Effect.Effect<A, DatabaseError, Database>) =>
    Effect.runPromise(Effect.provide(effect, services));
  return {
    get: (headerHash) => run(get(headerHash)),
    put: async (headerHash, manifest) => {
      // The queue datum's block_time is the last millisecond of block_slot,
      // even for an event-only block whose endTime precedes it.
      const { header } = decodeDaBlockManifest(manifest);
      const { blockSlot } = LucidData.from(
        Buffer.from(header).toString("hex"),
        SDK.Header,
      );
      const blockTime = new Date(slotToUnixTime(Number(blockSlot) + 1) - 1);
      await run(put(headerHash, manifest, blockTime, Origin.Own));
    },
    unlanded: () => run(unlanded),
    named: (blobIds) => run(named(blobIds)),
  };
};
