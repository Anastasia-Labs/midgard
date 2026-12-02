import { createHash } from "node:crypto";

import { MIDGARD_CONSENSUS_PROFILE_ID } from "@al-ft/midgard-core/consensus-profile";
import * as SDK from "@al-ft/midgard-sdk/core";
import { SqlClient } from "@effect/sql";
import { it } from "@effect/vitest";
import { Effect } from "effect";
import { describe, expect } from "vitest";

import {
  DaPayloadsDB,
  PendingBlockFinalizationsDB,
} from "../../src/database/index.js";
import { landApplied } from "../helpers/own-block-facts.js";
import { databaseFixtureBytes } from "./fixtures.bytes.js";
import { isolatedDb } from "./fixtures.environment.js";
import { daPayloadInsertFixture } from "./fixtures.events.js";

export const registerAvailabilityTests = () => {
  describe("DaPayloadsDB", () => {
    it.effect(
      "stores payloads idempotently and rejects conflicting bytes for a header",
      (_) =>
        isolatedDb(
          Effect.gen(function* () {
            const headerHash = databaseFixtureBytes("da-payload-header", 28);
            const payload = databaseFixtureBytes("da-payload-cbor", 48);
            const payloadHash = createHash("sha256").update(payload).digest();
            const insert = {
              [DaPayloadsDB.Columns.HEADER_HASH]: headerHash,
              [DaPayloadsDB.Columns.CONSENSUS_PROFILE_ID]:
                MIDGARD_CONSENSUS_PROFILE_ID,
              [DaPayloadsDB.Columns.VERSION]: 1,
              [DaPayloadsDB.Columns.PAYLOAD_CBOR]: payload,
              [DaPayloadsDB.Columns.PAYLOAD_SHA256]: payloadHash,
              [DaPayloadsDB.Columns.UTXOS_ROOT]: "11".repeat(32),
              [DaPayloadsDB.Columns.FORCED_TRANSACTIONS_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [DaPayloadsDB.Columns.TRANSACTIONS_ROOT]: "22".repeat(32),
              [DaPayloadsDB.Columns.DEPOSITS_ROOT]: "33".repeat(32),
              [DaPayloadsDB.Columns.WITHDRAWALS_ROOT]: "44".repeat(32),
              [DaPayloadsDB.Columns.TRANSITION_TRACE_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [DaPayloadsDB.Columns.EVENT_TO_STEP_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [DaPayloadsDB.Columns.VALIDATION_TRACES_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [DaPayloadsDB.Columns.WITHDRAWAL_COUNT]: 0n,
              [DaPayloadsDB.Columns.FORCED_TRANSACTION_COUNT]: 0n,
              [DaPayloadsDB.Columns.L2_TRANSACTION_COUNT]: 0n,
              [DaPayloadsDB.Columns.DEPOSIT_COUNT]: 0n,
              [DaPayloadsDB.Columns.TOTAL_EVENT_COUNT]: 0n,
              [DaPayloadsDB.Columns.TRANSITION_STEP_COUNT]: 0n,
              [DaPayloadsDB.Columns.VALIDATION_TRACE_COUNT]: 0n,
              [DaPayloadsDB.Columns.BLOCK_START_TIME]: new Date(
                "2026-06-12T00:00:00.000Z",
              ),
              [DaPayloadsDB.Columns.BLOCK_END_TIME]: new Date(
                "2026-06-12T00:00:10.000Z",
              ),
              [DaPayloadsDB.Columns.BLOCK_TIME]: new Date(
                "2026-06-12T00:00:10.000Z",
              ),
            } satisfies DaPayloadsDB.InsertInput;

            yield* DaPayloadsDB.upsertAvailable(insert);
            yield* DaPayloadsDB.upsertAvailable(insert);

            const stored = yield* DaPayloadsDB.retrieveByHeaderHash(headerHash);
            expect(stored._tag).toBe("Some");
            if (stored._tag === "Some") {
              expect(stored.value[DaPayloadsDB.Columns.PAYLOAD_CBOR]).toEqual(
                payload,
              );
            }

            const conflict = yield* Effect.either(
              DaPayloadsDB.upsertAvailable({
                ...insert,
                [DaPayloadsDB.Columns.PAYLOAD_CBOR]: Buffer.from([
                  ...payload,
                  0,
                ]),
              }),
            );
            expect(conflict._tag).toBe("Left");
          }),
        ),
    );

    it.effect(
      "rolls back a local-finalization mutation on DA conflict and retries idempotently",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const insert = {
              ...daPayloadInsertFixture("da-finalization-atomicity"),
              [DaPayloadsDB.Columns.BLOCK_START_TIME]: new Date(
                "2026-07-10T00:00:00.000Z",
              ),
              [DaPayloadsDB.Columns.BLOCK_END_TIME]: new Date(
                "2026-07-10T00:00:20.000Z",
              ),
              [DaPayloadsDB.Columns.BLOCK_TIME]: new Date(
                "2026-07-10T00:00:20.000Z",
              ),
            };
            yield* DaPayloadsDB.upsertAvailable(insert);
            const sql = yield* SqlClient.SqlClient;
            const transaction = Effect.gen(function* () {
              yield* sql`UPDATE da_payloads
              SET block_start_time = ${new Date("2026-07-11T00:00:00.000Z")}
              WHERE header_hash = ${insert.header_hash}`;
              yield* DaPayloadsDB.upsertAvailable({
                ...insert,
                [DaPayloadsDB.Columns.PAYLOAD_CBOR]: Buffer.from([
                  ...insert.payload_cbor,
                  0,
                ]),
              });
            });

            const failed = yield* Effect.either(
              sql.withTransaction(transaction),
            );
            expect(failed._tag).toBe("Left");
            const afterRollback = yield* DaPayloadsDB.retrieveByHeaderHash(
              insert.header_hash,
            );
            expect(afterRollback._tag).toBe("Some");
            if (afterRollback._tag === "Some") {
              expect(afterRollback.value.block_start_time).toEqual(
                insert.block_start_time,
              );
              expect(afterRollback.value.payload_cbor).toEqual(
                insert.payload_cbor,
              );
            }

            yield* sql.withTransaction(DaPayloadsDB.upsertAvailable(insert));
            yield* sql.withTransaction(DaPayloadsDB.upsertAvailable(insert));
          }),
        ),
    );

    it.effect(
      "retrieves only applied own-block journals missing DA payload rows",
      (_) =>
        isolatedDb(
          Effect.gen(function* () {
            const sql = yield* SqlClient.SqlClient;
            const missingHeader = databaseFixtureBytes(
              "missing-da-payload-finalized-header",
              28,
            );
            const coveredHeader = databaseFixtureBytes(
              "covered-da-payload-finalized-header",
              28,
            );
            const activeHeader = databaseFixtureBytes(
              "active-da-payload-header",
              28,
            );
            const baseTime = new Date("2026-06-12T00:00:00.000Z");
            const row = (headerHash: Buffer) => ({
              [PendingBlockFinalizationsDB.Columns.HEADER_HASH]: headerHash,
              [PendingBlockFinalizationsDB.Columns.HEADER_CBOR]: Buffer.from(
                "d87980",
                "hex",
              ),
              [PendingBlockFinalizationsDB.Columns.FORMAT_VERSION]:
                PendingBlockFinalizationsDB.PENDING_BLOCK_FINALIZATION_VERSION,
              [PendingBlockFinalizationsDB.Columns.REPLAY_KIND]:
                PendingBlockFinalizationsDB.PendingBlockFinalizationReplayKind
                  .LedgerDelta,
              [PendingBlockFinalizationsDB.Columns.HUB_ORACLE_POLICY_ID]:
                "de".repeat(28),
              [PendingBlockFinalizationsDB.Columns.CONSENSUS_PROFILE_ID]:
                MIDGARD_CONSENSUS_PROFILE_ID,
              [PendingBlockFinalizationsDB.Columns.STATE_QUEUE_LEASE_TOKEN]:
                "lease",
              [PendingBlockFinalizationsDB.Columns.BASE_SNAPSHOT_ID]:
                "snapshot",
              [PendingBlockFinalizationsDB.Columns.BASE_TAIL_OUT_REF]: "base#0",
              [PendingBlockFinalizationsDB.Columns.BASE_TAIL_HEADER_HASH]:
                databaseFixtureBytes("base-tail-header", 28),
              [PendingBlockFinalizationsDB.Columns.BASE_TAIL_DATUM_CBOR]:
                "d87980",
              [PendingBlockFinalizationsDB.Columns.BASE_UTXOS_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [PendingBlockFinalizationsDB.Columns
                .BASE_FORCED_TRANSACTIONS_ROOT]: SDK.EMPTY_MERKLE_TREE_ROOT,
              [PendingBlockFinalizationsDB.Columns.BASE_TRANSACTIONS_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [PendingBlockFinalizationsDB.Columns.BASE_DEPOSITS_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [PendingBlockFinalizationsDB.Columns.BASE_WITHDRAWALS_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [PendingBlockFinalizationsDB.Columns.BLOCK_START_TIME]: baseTime,
              [PendingBlockFinalizationsDB.Columns.BLOCK_END_TIME]: new Date(
                baseTime.getTime() + 1_000,
              ),
              [PendingBlockFinalizationsDB.Columns.BLOCK_TIME]: new Date(
                baseTime.getTime() + 1_000,
              ),
              [PendingBlockFinalizationsDB.Columns.EXPECTED_UTXOS_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [PendingBlockFinalizationsDB.Columns
                .EXPECTED_FORCED_TRANSACTIONS_ROOT]: SDK.EMPTY_MERKLE_TREE_ROOT,
              [PendingBlockFinalizationsDB.Columns.EXPECTED_TRANSACTIONS_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [PendingBlockFinalizationsDB.Columns.EXPECTED_DEPOSITS_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [PendingBlockFinalizationsDB.Columns.EXPECTED_WITHDRAWALS_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [PendingBlockFinalizationsDB.Columns
                .EXPECTED_TRANSITION_TRACE_ROOT]: SDK.EMPTY_MERKLE_TREE_ROOT,
              [PendingBlockFinalizationsDB.Columns
                .EXPECTED_VALIDATION_TRACES_ROOT]: SDK.EMPTY_MERKLE_TREE_ROOT,
              [PendingBlockFinalizationsDB.Columns
                .EXPECTED_VALIDATION_TRACE_COUNT]: 0n,
              [PendingBlockFinalizationsDB.Columns.EXPECTED_EVENT_TO_STEP_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [PendingBlockFinalizationsDB.Columns.EXPECTED_WITHDRAWAL_COUNT]:
                0n,
              [PendingBlockFinalizationsDB.Columns
                .EXPECTED_FORCED_TRANSACTION_COUNT]: 0n,
              [PendingBlockFinalizationsDB.Columns
                .EXPECTED_L2_TRANSACTION_COUNT]: 0n,
              [PendingBlockFinalizationsDB.Columns.EXPECTED_DEPOSIT_COUNT]: 0n,
              [PendingBlockFinalizationsDB.Columns.EXPECTED_TOTAL_EVENT_COUNT]:
                0n,
              [PendingBlockFinalizationsDB.Columns
                .EXPECTED_TRANSITION_STEP_COUNT]: 0n,
              [PendingBlockFinalizationsDB.Columns.LEDGER_DELTA_SPENT]:
                JSON.stringify([]),
              [PendingBlockFinalizationsDB.Columns.LEDGER_DELTA_PRODUCED]:
                JSON.stringify([]),
            });
            yield* sql`INSERT INTO ${sql(
              PendingBlockFinalizationsDB.tableName,
            )} ${sql.insert([
              row(missingHeader),
              row(coveredHeader),
              row(activeHeader),
            ])}`;
            yield* landApplied(
              missingHeader,
              databaseFixtureBytes("base-tail-header", 28),
            );
            yield* landApplied(coveredHeader, missingHeader);
            yield* DaPayloadsDB.upsertAvailable({
              [DaPayloadsDB.Columns.HEADER_HASH]: coveredHeader,
              [DaPayloadsDB.Columns.CONSENSUS_PROFILE_ID]:
                MIDGARD_CONSENSUS_PROFILE_ID,
              [DaPayloadsDB.Columns.VERSION]: 1,
              [DaPayloadsDB.Columns.PAYLOAD_CBOR]: Buffer.from("a100", "hex"),
              [DaPayloadsDB.Columns.PAYLOAD_SHA256]: createHash("sha256")
                .update(Buffer.from("a100", "hex"))
                .digest(),
              [DaPayloadsDB.Columns.UTXOS_ROOT]: SDK.EMPTY_MERKLE_TREE_ROOT,
              [DaPayloadsDB.Columns.FORCED_TRANSACTIONS_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [DaPayloadsDB.Columns.TRANSACTIONS_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [DaPayloadsDB.Columns.DEPOSITS_ROOT]: SDK.EMPTY_MERKLE_TREE_ROOT,
              [DaPayloadsDB.Columns.WITHDRAWALS_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [DaPayloadsDB.Columns.TRANSITION_TRACE_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [DaPayloadsDB.Columns.EVENT_TO_STEP_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [DaPayloadsDB.Columns.VALIDATION_TRACES_ROOT]:
                SDK.EMPTY_MERKLE_TREE_ROOT,
              [DaPayloadsDB.Columns.WITHDRAWAL_COUNT]: 0n,
              [DaPayloadsDB.Columns.FORCED_TRANSACTION_COUNT]: 0n,
              [DaPayloadsDB.Columns.L2_TRANSACTION_COUNT]: 0n,
              [DaPayloadsDB.Columns.DEPOSIT_COUNT]: 0n,
              [DaPayloadsDB.Columns.TOTAL_EVENT_COUNT]: 0n,
              [DaPayloadsDB.Columns.TRANSITION_STEP_COUNT]: 0n,
              [DaPayloadsDB.Columns.VALIDATION_TRACE_COUNT]: 0n,
              [DaPayloadsDB.Columns.BLOCK_START_TIME]: baseTime,
              [DaPayloadsDB.Columns.BLOCK_END_TIME]: new Date(
                baseTime.getTime() + 1_000,
              ),
              [DaPayloadsDB.Columns.BLOCK_TIME]: new Date(
                baseTime.getTime() + 1_000,
              ),
            });

            const missing =
              yield* PendingBlockFinalizationsDB.retrieveAppliedMissingDaPayloads(
                {
                  limit: 10,
                },
              );
            expect(
              missing.map((record) =>
                record[
                  PendingBlockFinalizationsDB.Columns.HEADER_HASH
                ].toString("hex"),
              ),
            ).toEqual([missingHeader.toString("hex")]);

            const covered =
              yield* PendingBlockFinalizationsDB.retrieveAppliedMissingDaPayloads(
                {
                  headerHash: coveredHeader,
                  limit: 10,
                },
              );
            expect(covered).toEqual([]);
          }),
        ),
    );
  });
};
