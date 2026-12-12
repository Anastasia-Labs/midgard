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

it.effect(
  "keeps transaction order and acceptance time at the maximum block count",
  () =>
    isolatedDb(
      Effect.gen(function* () {
        const headerHash = header("max-block");
        const input = journalFixture(headerHash);
        const start = new Date(input.blockEndTime.getTime() - MAX_TXS);
        const mempoolTxs = Array.from({ length: MAX_TXS }, (_, index) => {
          // Use descending IDs so any accidental sorting changes the order.
          const id = Buffer.alloc(32);
          id.writeUInt32BE(MAX_TXS - index, 28);
          return {
            tx_id: id,
            time_stamp_tz: new Date(start.getTime() + index),
          };
        });
        yield* prepareUnderTestLease({
          ...input,
          metadata: {
            ...input.metadata,
            expectedCounts: {
              ...input.metadata.expectedCounts,
              l2TransactionCount: BigInt(MAX_TXS),
              totalEventCount: BigInt(MAX_TXS),
              transitionStepCount: BigInt(MAX_TXS),
            },
          },
          mempoolTxs,
        });
        const sql = yield* SqlClient.SqlClient;
        const [stored] = yield* sql<{ count: number }>`
          SELECT COUNT(*)::int AS count
          FROM pending_block_finalization_txs
          WHERE header_hash = ${headerHash}
            AND encode(member_id, 'hex') = lpad(to_hex(${MAX_TXS}::int - ordinal), 64, '0')
            AND source_time_stamp_tz = ${start}::timestamptz + ordinal * interval '1 millisecond'`;
        expect(stored!.count).toBe(MAX_TXS);
      }),
    ),
  { timeout: 120_000 },
);
