/**
 * The DA payload of an own block around its landing, for tests. One holder
 * at a time: the block's journal keeps the payload its commit built until
 * the block first lands, and `da_payloads` holds it from then on.
 */
import { SqlClient } from "@effect/sql";
import { Effect, Option } from "effect";

import {
  DaPayloadsDB,
  PendingBlockFinalizationsDB,
} from "../../src/database/index.js";
import { buildDaPayloadInsert } from "../../src/workers/commit-block-header/da-payload.build-da-payload-insert.js";

/** The payloads held for the block `header`, as hex, by holder. */
export const heldDaPayloads = (header: Buffer) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const journal = yield* sql<{ payload_cbor: Buffer }>`SELECT payload_cbor
      FROM pending_block_finalization_da_payloads
      WHERE header_hash = ${header}`;
    const stored = yield* DaPayloadsDB.retrieveByHeaderHash(header);
    return {
      journal: journal.map((row) => row.payload_cbor.toString("hex")),
      stored: Option.toArray(stored).map((row) =>
        row.payload_cbor.toString("hex"),
      ),
    };
  });

/**
 * Stores the payload the journal's members of the block `header` rebuild.
 * The rebuild checks its payload against the header's commitments, and
 * storing one that differs from the stored payload is refused: this succeeds
 * only when the stored payload is the one the members rebuild.
 */
export const storeRebuiltDaPayload = (header: Buffer) =>
  Effect.gen(function* () {
    const record = Option.getOrThrow(
      yield* PendingBlockFinalizationsDB.retrieveByHeaderHash(header, true),
    );
    yield* DaPayloadsDB.upsertAvailable(
      yield* buildDaPayloadInsert({ record }),
    );
  });
