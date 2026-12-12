/**
 * The own-block journal stores a block at the consensus maximum of L2
 * transactions: every member table takes all of its rows.
 */
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { SqlClient } from "@effect/sql";
import { it } from "@effect/vitest";
import { Effect } from "effect";
import { expect } from "vitest";

import { prepareUnderTestLease } from "./helpers/mutation-lease.js";
import {
  header,
  isolatedDb,
  journalFixture,
} from "./helpers/own-journal-fixture.js";

const MAX_TXS = Number(MIDGARD_CONSENSUS_LIMITS.maxL2TransactionCount);

const id = (index: number, length: number) => {
  const bytes = Buffer.alloc(length);
  bytes.writeUInt32BE(index, length - 4);
  return bytes;
};

it.effect(
  "stores every member of a block at the maximum L2 transaction count",
  () =>
    isolatedDb(
      Effect.gen(function* () {
        const headerHash = header("max-block");
        const input = journalFixture(headerHash);
        const mempoolTxs = Array.from({ length: MAX_TXS }, (_, index) => ({
          tx_id: id(index, 32),
          tx: id(index, 8),
          time_stamp_tz: input.blockEndTime,
        }));
        const retained = Array.from({ length: MAX_TXS }, (_, index) => ({
          keyCbor: id(index, 8),
          valueCbor: id(index, 8),
        }));
        yield* prepareUnderTestLease({
          ...input,
          mempoolTxIds: mempoolTxs.map((entry) => entry.tx_id),
          mempoolTxs,
          mempoolTxSourceTable: "mempool",
          transitionTraceMembers: retained,
          eventToStepMembers: retained,
          validationTraceMembers: retained,
        } as never);
        const sql = yield* SqlClient.SqlClient;
        const stored = yield* sql<{ members: string; count: string }>`
          SELECT 'txs' AS members, COUNT(*)::text AS count
            FROM pending_block_finalization_txs WHERE header_hash = ${headerHash}
              AND source_id = member_id AND source_table = 'mempool'
              AND encode(member_id, 'hex') = lpad(to_hex(ordinal), 64, '0')
          UNION ALL SELECT 'transition trace', COUNT(*)::text
            FROM pending_block_finalization_transition_trace WHERE header_hash = ${headerHash}
              AND source_id = member_id AND source_table = 'pending_block_finalization_transition_trace'
              AND encode(member_id, 'hex') = lpad(to_hex(ordinal), 16, '0')
          UNION ALL SELECT 'event to step', COUNT(*)::text
            FROM pending_block_finalization_event_to_step WHERE header_hash = ${headerHash}
              AND source_id = member_id AND source_table = 'pending_block_finalization_event_to_step'
              AND encode(member_id, 'hex') = lpad(to_hex(ordinal), 16, '0')
          UNION ALL SELECT 'validation traces', COUNT(*)::text
            FROM pending_block_finalization_validation_traces WHERE header_hash = ${headerHash}
              AND source_id = member_id AND source_table = 'pending_block_finalization_validation_traces'
              AND encode(member_id, 'hex') = lpad(to_hex(ordinal), 16, '0')`;
        expect(
          Object.fromEntries(stored.map((row) => [row.members, row.count])),
        ).toEqual({
          txs: MAX_TXS.toString(),
          "transition trace": MAX_TXS.toString(),
          "event to step": MAX_TXS.toString(),
          "validation traces": MAX_TXS.toString(),
        });
      }),
    ),
  { timeout: 120_000 },
);
