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
import type { CommitteeStoreReadinessCounts } from "../src/store.committee-store.js";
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

/** The readiness counts, computed by scanning every row. */
const scannedCounts = async (
  client: Client,
): Promise<CommitteeStoreReadinessCounts> => {
  const row = (
    await client.query<Record<string, string>>(`
      SELECT
        (SELECT count(*) FROM committee_state_queue_headers) AS headers,
        (SELECT count(*) FROM committee_da_payloads
          WHERE record->>'validationStatus' = 'verified') AS verified,
        (SELECT count(*) FROM committee_da_signatures) AS signatures
    `)
  ).rows[0]!;
  return {
    discoveredHeaders: Number(row.headers),
    verifiedPayloads: Number(row.verified),
    signatures: Number(row.signatures),
  };
};

const hash = (index: number): string =>
  index.toString(16).padStart(2, "0").repeat(28);
const digest = (index: number): string =>
  index.toString(16).padStart(2, "0").repeat(32);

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
      declared.find((table) => table.table === "committee_da_signatures")
        ?.tableClass,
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

  it("keeps the readiness counters equal to a full scan through single- and many-row inserts, updates and deletes, and reseeds them on open", async () => {
    const database = await testStoreDatabase();
    const store = await openTestCommitteeStore(database);
    await withClient(database.url, async (client) => {
      const statuses = [
        "attested",
        "attested",
        "attested",
        "merged",
        "attested",
      ];
      for (const [index, status] of statuses.entries())
        await client.query(
          "INSERT INTO committee_state_queue_headers (header_hash, record) VALUES ($1, $2)",
          [hash(index + 1), { status }],
        );
      for (const [index, validationStatus] of [
        "verified",
        "fetched",
        "verified",
        "verified",
        "verified",
      ].entries())
        await client.query(
          "INSERT INTO committee_da_payloads (header_hash, record) VALUES ($1, $2)",
          [hash(index + 1), { validationStatus }],
        );
      await client.query(
        "UPDATE committee_da_payloads SET record = $2 WHERE header_hash = $1",
        [hash(2), { validationStatus: "verified" }],
      );
      await client.query(
        "UPDATE committee_da_payloads SET record = $2 WHERE header_hash = $1",
        [hash(3), { validationStatus: "rejected" }],
      );
      await client.query(
        "UPDATE committee_da_payloads SET record = $2 WHERE header_hash = $1",
        [hash(4), { validationStatus: "rejected" }],
      );
      await client.query(
        "DELETE FROM committee_da_payloads WHERE header_hash = $1",
        [hash(1)],
      );
      for (const signer of [0, 1, 2])
        await client.query(
          "INSERT INTO committee_da_signatures (header_hash, commitment_digest, signer_index, record) VALUES ($1, $2, $3, '{}')",
          [hash(1), digest(9), signer],
        );
      await client.query(
        "DELETE FROM committee_da_signatures WHERE signer_index = 1",
      );
      const scanned = await scannedCounts(client);
      expect(scanned).toEqual({
        discoveredHeaders: 5,
        verifiedPayloads: 2,
        signatures: 2,
      });
      await expect(store.readinessCounts()).resolves.toEqual(scanned);

      // Statements that change many rows at once, as retirement and
      // upserts do: each counter moves by every row the statement changed.
      // One insert and one update in a single upsert.
      await client.query(
        `INSERT INTO committee_da_payloads (header_hash, record)
         VALUES ($1, $3), ($2, $3)
         ON CONFLICT (header_hash) DO UPDATE SET record = EXCLUDED.record`,
        [hash(1), hash(3), { validationStatus: "verified" }],
      );
      await client.query("DELETE FROM committee_da_signatures");
      await client.query(
        `INSERT INTO committee_da_signatures (header_hash, commitment_digest, signer_index, record)
         SELECT $1, $2, signer, '{}' FROM generate_series(0, 2) signer`,
        [hash(2), digest(9)],
      );
      await client.query(
        "DELETE FROM committee_state_queue_headers WHERE header_hash = ANY($1)",
        [[hash(4), hash(5)]],
      );
      const afterStatements = await scannedCounts(client);
      expect(afterStatements).toEqual({
        discoveredHeaders: 3,
        verifiedPayloads: 4,
        signatures: 3,
      });
      await expect(store.readinessCounts()).resolves.toEqual(afterStatements);
      // A store created before the counters: they are seeded from the rows.
      await client.query("DELETE FROM committee_store_counts");
    });
    await closeTestCommitteeStore(store);
    const reopened = await openTestCommitteeStore(database);
    const scanned = await withClient(database.url, scannedCounts);
    await expect(reopened.readinessCounts()).resolves.toEqual(scanned);
  });

  it("runs the schema statements only on a connection that still holds the instance lock", async () => {
    const database = await testStoreDatabase();
    await closeTestCommitteeStore(await openTestCommitteeStore(database));
    const counters = () =>
      withClient(database.url, async (client) =>
        (
          await client.query<{ readonly name: string }>(
            "SELECT name FROM committee_store_counts ORDER BY name",
          )
        ).rows.map((row) => row.name),
      );
    const seeded = await counters();
    expect(seeded).not.toEqual([]);
    // A store whose counters are gone: the schema statements reseed them.
    await withClient(database.url, (client) =>
      client.query("DELETE FROM committee_store_counts"),
    );
    const pool = new Pool({ connectionString: database.url });
    try {
      const lost = new Error("the instance lock is no longer held");
      await expect(
        initializeCommitteeSchema(
          pool,
          {
            assertHeldAtServer: async () => {
              throw lost;
            },
          },
          {},
          () => undefined,
        ),
      ).rejects.toBe(lost);
      // The seeding statement did not run.
      expect(await counters()).toEqual([]);

      await initializeCommitteeSchema(
        pool,
        { assertHeldAtServer: async () => undefined },
        {},
        () => undefined,
      );
      expect(await counters()).toEqual(seeded);
    } finally {
      await pool.end();
    }
  });
});
