import { randomBytes } from "node:crypto";

import { Client } from "pg";
import { afterAll, beforeAll, describe, expect, it, vi } from "vitest";

import { PostgresPublicRetainedDaStore } from "../src/store/public-retained-da.js";
import {
  fakePool,
  openWith,
  readOnlyAccess,
} from "./helpers/public-retained-da-pool.js";

const HEADER_HASH = Buffer.alloc(28, 0xab);

describe("PostgresPublicRetainedDaStore", () => {
  it("accepts only the exact SELECT-only login and reads the two public tables", async () => {
    const fake = fakePool();
    const store = await openWith(fake.pool);
    await expect(store.getBlockManifest(HEADER_HASH)).resolves.toBeUndefined();
    await expect(store.isHeldBlob(Buffer.alloc(32))).resolves.toBe(false);
    expect(
      fake.queries.filter((query) => query === "BEGIN READ ONLY"),
    ).toHaveLength(3);
    expect(
      fake.queries.some((query) =>
        /^\s*(?:INSERT|UPDATE|DELETE|TRUNCATE)\b/imu.test(query),
      ),
    ).toBe(false);
    await store.close();
    expect(fake.release).toHaveBeenCalledTimes(3);
    expect(fake.end).toHaveBeenCalledOnce();
  });

  it("rejects SET ROLE-style masquerading even when current_user is the reader", async () => {
    const fake = fakePool({
      access: readOnlyAccess({ session_user: "privileged_login" }),
    });
    await expect(openWith(fake.pool)).rejects.toThrow(/SELECT-only role/u);
    expect(fake.end).toHaveBeenCalledOnce();
  });

  it("rejects a DML-capable login and inherited privileged memberships", async () => {
    await expect(
      openWith(
        fakePool({ access: readOnlyAccess({ blocks_write: true }) }).pool,
      ),
    ).rejects.toThrow(/SELECT-only role/u);
    await expect(
      openWith(
        fakePool({ access: readOnlyAccess({ privileged_membership: true }) })
          .pool,
      ),
    ).rejects.toThrow(/SELECT-only role/u);
  });

  it.each([
    { blocks_select: false },
    { block_blobs_select: false },
    { blocks_write: true },
    { block_blobs_write: true },
  ])("rejects a login with %j on a held-block table", async (access) => {
    const fake = fakePool({ access: readOnlyAccess(access) });
    await expect(openWith(fake.pool)).rejects.toThrow(/SELECT-only role/u);
    expect(fake.end).toHaveBeenCalledOnce();
  });

  it("rejects a changed current role and privileged role attributes", async () => {
    for (const access of [
      readOnlyAccess({ current_user: "writer" }),
      readOnlyAccess({ rolsuper: true }),
      readOnlyAccess({ broad_role_membership: true }),
    ]) {
      await expect(openWith(fakePool({ access }).pool)).rejects.toThrow(
        /SELECT-only role/u,
      );
    }
  });
});

/**
 * The privilege probe in `assertReadOnlyRole` is a SQL claim about a real
 * PostgreSQL cluster: "this login cannot write the retained-evidence tables".
 * A fake client can only replay whatever booleans a test hands it, so the
 * claim is settled here against a real server — the probe SQL is run against
 * actual roles and grants, and PostgreSQL itself decides the answers.
 *
 * This suite fails closed: with no reachable cluster it errors, it never
 * skips. CI provides one (midgard-node-ci `postgres` service, POSTGRES_*), and
 * locally the workspace test server does — `scripts/start-test-postgres.sh`
 * on 127.0.0.1:5433, which is the default every other Postgres-touching suite
 * discovers through the same POSTGRES_* variables.
 */
describe("PostgresPublicRetainedDaStore against a real PostgreSQL cluster", () => {
  const suffix = randomBytes(6).toString("hex");
  const databaseName = `midgard_public_reader_${suffix}`;
  const readerRole = `midgard_public_reader_${suffix}`;
  const readerPassword = `pw_${suffix}`;
  const admin = {
    host: process.env.POSTGRES_HOST ?? "127.0.0.1",
    port: Number(process.env.POSTGRES_PORT ?? "5433"),
    user: process.env.POSTGRES_USER ?? "postgres",
    password: process.env.POSTGRES_PASSWORD ?? "postgres",
  };
  const readerUrl = `postgresql://${readerRole}:${readerPassword}@${admin.host}:${admin.port.toString()}/${databaseName}`;
  let clusterClient: Client;
  let dbClient: Client;

  const adminClient = async (database: string): Promise<Client> => {
    const client = new Client({ ...admin, database });
    await client.connect();
    return client;
  };

  beforeAll(async () => {
    clusterClient = await adminClient(process.env.POSTGRES_DB ?? "postgres");
    await clusterClient.query(`CREATE DATABASE ${databaseName}`);
    await clusterClient.query(
      `CREATE ROLE ${readerRole} LOGIN PASSWORD '${readerPassword}'`,
    );
    dbClient = await adminClient(databaseName);
    await dbClient.query(
      "CREATE TABLE committee_blocks (header_hash bytea PRIMARY KEY, header bytea NOT NULL)",
    );
    await dbClient.query(
      "CREATE TABLE committee_block_blobs (header_hash bytea NOT NULL, position smallint NOT NULL, blob_id bytea NOT NULL, byte_length integer NOT NULL)",
    );
    await dbClient.query(
      "INSERT INTO committee_blocks (header_hash, header) VALUES ($1, $2)",
      [HEADER_HASH, Buffer.of(0x80)],
    );
    await dbClient.query(
      `GRANT CONNECT ON DATABASE ${databaseName} TO ${readerRole}`,
    );
    await dbClient.query(`GRANT USAGE ON SCHEMA public TO ${readerRole}`);
    await dbClient.query(
      `GRANT SELECT ON committee_blocks, committee_block_blobs TO ${readerRole}`,
    );
  }, 60_000);

  afterAll(async () => {
    await dbClient?.end();
    await clusterClient?.query(`DROP DATABASE IF EXISTS ${databaseName}`);
    await clusterClient?.query(`DROP ROLE IF EXISTS ${readerRole}`);
    await clusterClient?.end();
  }, 60_000);

  const openReal = () =>
    PostgresPublicRetainedDaStore.open({
      databaseUrl: readerUrl,
      expectedRole: readerRole,
      deploymentFingerprint: "cd".repeat(28),
    });

  it("keeps serving after the server terminates an idle pooled connection", async () => {
    // pg re-emits an idle client's connection error on the pool, which
    // crashes the process unless the pool has an error listener.
    const stderr = vi.spyOn(process.stderr, "write");
    const store = await openReal();
    try {
      await expect(store.isHeldBlob(Buffer.alloc(32))).resolves.toBe(false);
      const terminated = await clusterClient.query<{
        readonly terminated: boolean;
      }>(
        "SELECT pg_terminate_backend(pid) AS terminated FROM pg_stat_activity WHERE usename = $1",
        [readerRole],
      );
      expect(terminated.rows.map((row) => row.terminated)).toContain(true);
      await vi.waitFor(
        () =>
          expect(stderr).toHaveBeenCalledWith(
            expect.stringContaining('"event":"public_retained_da_pool_error"'),
          ),
        { timeout: 10_000 },
      );
      await expect(store.isHeldBlob(Buffer.alloc(32))).resolves.toBe(false);
    } finally {
      stderr.mockRestore();
      await store.close();
    }
  }, 60_000);

  it("refuses a login that inherits pg_read_all_data", async () => {
    await dbClient.query(`GRANT pg_read_all_data TO ${readerRole}`);
    try {
      await expect(openReal()).rejects.toThrow(/SELECT-only role/u);
    } finally {
      await dbClient.query(`REVOKE pg_read_all_data FROM ${readerRole}`);
    }
    const store = await openReal();
    await store.close();
  }, 60_000);

  it("has no write path even for a superuser inside BEGIN READ ONLY", async () => {
    // The second barrier, decided by the server rather than by a double: a
    // DELETE inside the store's transaction mode is rejected with 25006 even
    // for the cluster owner, so no privilege escalation reopens the pruning
    // path the store deliberately lacks.
    await dbClient.query("BEGIN READ ONLY");
    await expect(
      dbClient.query("DELETE FROM committee_blocks"),
    ).rejects.toMatchObject({ code: "25006" });
    await dbClient.query("ROLLBACK");
    // Nothing was pruned.
    const remaining = await dbClient.query<{ readonly count: string }>(
      "SELECT count(*)::text AS count FROM committee_blocks",
    );
    expect(remaining.rows[0]?.count).toBe("1");
  }, 60_000);

  it("refuses the reader's own DELETE attempt with a privilege error", async () => {
    const reader = new Client({
      ...admin,
      user: readerRole,
      password: readerPassword,
      database: databaseName,
    });
    await reader.connect();
    try {
      await expect(
        reader.query("DELETE FROM committee_blocks"),
      ).rejects.toMatchObject({ code: "42501" });
    } finally {
      await reader.end();
    }
  }, 60_000);
});
