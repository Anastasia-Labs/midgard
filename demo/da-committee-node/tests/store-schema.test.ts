import {
  createTemporalRegistry,
  followerSchema,
} from "@al-ft/midgard-l1-follower";
import { declaredTables, lintSchema } from "@al-ft/midgard-l1-follower/lint";
import { Client, Pool } from "pg";
import { describe, expect, it } from "vitest";

import {
  COMMITTEE_QUEUE_TABLE,
  COMMITTEE_QUEUE_TABLE_SPEC,
  committeeSchema,
} from "../src/l1/follower/queue-table.js";
import {
  COMMITTEE_STORE_TABLES_SQL,
  initializeCommitteeSchema,
} from "../src/store/postgres.schema.js";
import {
  closeTestCommitteeStore,
  openTestCommitteeStore,
  testStoreDatabase,
} from "./helpers/committee-store.js";

const committeeStoreSchema = {
  namespace: "committee-store",
  sql: COMMITTEE_STORE_TABLES_SQL,
};

const withClient = async <T>(
  url: string,
  run: (client: Client) => Promise<T>,
): Promise<T> => {
  const client = new Client({ connectionString: url });
  await client.connect();
  try {
    return await run(client);
  } finally {
    await client.end();
  }
};

describe("committee store schema", () => {
  it("passes the schema lint alongside the follower's tables, every committee table classed", () => {
    expect(
      lintSchema(
        [
          followerSchema("postgres"),
          committeeSchema("postgres"),
          committeeStoreSchema,
        ],
        createTemporalRegistry([COMMITTEE_QUEUE_TABLE_SPEC]),
      ),
    ).toEqual([]);
    const declared = declaredTables([committeeStoreSchema]);
    expect(
      declared.find((table) => table.table === "committee_blocks")?.tableClass,
    ).toBe("B");
  });

  it("creates exactly the tables its schema declares", async () => {
    const database = await testStoreDatabase();
    const store = await openTestCommitteeStore(database);
    await closeTestCommitteeStore(store);
    const created = await withClient(database.url, async (client) =>
      (
        await client.query<{ readonly table_name: string }>(
          "SELECT table_name FROM information_schema.tables WHERE table_schema = 'public' ORDER BY table_name",
        )
      ).rows.map((row) => row.table_name),
    );
    expect(created).not.toContain(COMMITTEE_QUEUE_TABLE);
    expect(created).toEqual(
      declaredTables([committeeStoreSchema])
        .map((table) => table.table)
        .sort(),
    );
  });

  it("runs the schema statements only on a connection that still holds the instance lock", async () => {
    const database = await testStoreDatabase();
    const table = () =>
      withClient(
        database.url,
        async (client) =>
          (
            await client.query<{ name: string | null }>(
              "SELECT to_regclass('committee_blocks') AS name",
            )
          ).rows[0]!.name,
      );
    const pool = new Pool({ connectionString: database.url });
    try {
      const lost = new Error("the instance lock is no longer held");
      await expect(
        initializeCommitteeSchema(pool, {
          assertHeldAtServer: async () => {
            throw lost;
          },
        }),
      ).rejects.toBe(lost);
      expect(await table()).toBeNull();

      await initializeCommitteeSchema(pool, {
        assertHeldAtServer: async () => undefined,
      });
      expect(await table()).toBe("committee_blocks");
    } finally {
      await pool.end();
    }
  });
});
