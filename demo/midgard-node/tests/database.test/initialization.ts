import { SqlClient } from "@effect/sql";
import { it } from "@effect/vitest";
import { Effect } from "effect";
import { describe, expect } from "vitest";

import { isolatedDb } from "./fixtures.environment.js";

export const registerInitializationTests = () => {
  describe("Database: initialization and basic operations", () => {
    it.effect("initialize and flush", (_) =>
      isolatedDb(
        Effect.gen(function* () {
          // Smoke select to ensure connection works
          const sql = yield* SqlClient.SqlClient;
          const now = yield* sql<Date>`SELECT NOW()`;
          expect(now.length).toBeGreaterThan(0);
        }),
      ),
    );

    it.effect(
      "requires every active mempool row to carry canonical transaction bytes",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const sql = yield* SqlClient.SqlClient;
            const columns = yield* sql<{
              readonly is_nullable: "YES" | "NO";
            }>`SELECT is_nullable
            FROM information_schema.columns
            WHERE table_schema = 'public'
              AND table_name = 'mempool'
              AND column_name = 'tx'`;
            expect(columns).toHaveLength(1);
            expect(columns[0]?.is_nullable).toBe("NO");
          }),
        ),
    );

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
