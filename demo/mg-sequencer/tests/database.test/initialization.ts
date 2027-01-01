import { SqlClient } from "@effect/sql";
import { it } from "@effect/vitest";
import { Effect } from "effect";
import { describe, expect } from "vitest";

import { isolatedDb } from "./fixtures.environment.js";

export const registerInitializationTests = () => {
  describe("Database: initialization and basic operations", () => {
    it.effect(
      "keeps only the rebuildable transaction-delta cache unlogged",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const sql = yield* SqlClient.SqlClient;
            const persistence = yield* sql<{
              readonly relation_name: string;
              readonly persistence: "p" | "u";
            }>`SELECT relname AS relation_name, relpersistence AS persistence
          FROM pg_class
          WHERE relname IN (
            'mempool_tx_deltas',
            'mempool',
            'tx_rejections'
          )
          ORDER BY relname`;
            expect(persistence).toEqual([
              { relation_name: "mempool", persistence: "p" },
              { relation_name: "mempool_tx_deltas", persistence: "u" },
              { relation_name: "tx_rejections", persistence: "p" },
            ]);
          }),
        ),
    );
  });
};
