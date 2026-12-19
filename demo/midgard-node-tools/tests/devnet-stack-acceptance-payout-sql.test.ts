import postgres from "postgres";
import { afterAll, beforeAll, expect, it, vi } from "vitest";

import { AcceptanceReadSockets } from "../src/devnet-stack/acceptance-payout-sources.js";
import { readAcceptanceSettlements } from "../src/devnet-stack/acceptance-payout-sql.js";
import type { RunEnv } from "../src/devnet-stack/layout.js";
import { collectorFixture } from "./devnet-stack-acceptance-payout-collector.fixtures.js";

const prefix = process.env.MIDGARD_TEST_DATABASE_PREFIX;
if (prefix === undefined || !/^[a-z][a-z0-9_]*$/u.test(prefix))
  throw new Error("payout SQL probe requires a safe unique test prefix");
const database = `${prefix}_sql_${process.pid}`;
const host = process.env.POSTGRES_HOST ?? "127.0.0.1";
const port = Number(process.env.POSTGRES_PORT ?? "5433");
const deployment = "33".repeat(28);
const maintenance = postgres({
  host,
  port,
  user: "postgres",
  password: "postgres",
  database: "postgres",
  max: 1,
  onnotice: () => {},
});
const sql = postgres({
  host,
  port,
  user: "postgres",
  password: "postgres",
  database,
  max: 1,
  onnotice: () => {},
});
const run = {
  postgresPort: port,
  postgresUser: "postgres",
  postgresPassword: "postgres",
  postgresDatabase: database,
} as RunEnv;
let created = false;
const noReaders = async () => {
  const deadline = Date.now() + 6000;
  for (;;) {
    const active =
      await maintenance`SELECT count(*)::text AS n FROM pg_stat_activity
      WHERE datname = ${database} AND application_name = 'midgard-exact-payout-reader'`;
    if (active[0]!.n === "0") return;
    if (Date.now() > deadline)
      throw new Error("read backend exceeded its 5s statement budget");
    await new Promise((resolve) => setTimeout(resolve, 10));
  }
};
beforeAll(async () => {
  if (process.env.MIDGARD_SKIP_DB_TESTS === "1") return;
  await maintenance.unsafe(`CREATE DATABASE "${database}"`);
  created = true;
  await sql`CREATE TABLE gate_fixture (singleton boolean, applied_generation bigint, pending_reason text)`;
  await sql`INSERT INTO gate_fixture VALUES (true, 9, NULL)`;
  await sql.unsafe(`CREATE FUNCTION assert_read_only() RETURNS boolean LANGUAGE plpgsql AS $$ BEGIN
    IF current_setting('default_transaction_read_only') <> 'on'
       OR current_setting('transaction_read_only') <> 'on'
       OR current_setting('statement_timeout') <> '5s' THEN RAISE EXCEPTION 'read flags refused'; END IF;
    RETURN true; END $$`);
  await sql`CREATE VIEW node_follower_write_gate AS SELECT * FROM gate_fixture WHERE assert_read_only()`;
  await sql`CREATE TABLE node_deployment (singleton boolean PRIMARY KEY, hub_oracle_policy_id text NOT NULL)`;
  await sql`INSERT INTO node_deployment (singleton, hub_oracle_policy_id) VALUES (true, ${deployment})`;
});
afterAll(async () => {
  await sql.end();
  if (created) {
    await noReaders();
    await maintenance.unsafe(`DROP DATABASE "${database}"`);
  }
  await maintenance.end();
});
const read = (
  fixture: ReturnType<typeof collectorFixture>,
  hubOraclePolicyId = deployment,
) => readAcceptanceSettlements(run, fixture.scope, hubOraclePolicyId);

it.skipIf(process.env.MIDGARD_SKIP_DB_TESTS === "1")(
  "uses actual startup default-read-only plus transaction read-only and 5s statement timeout",
  async () => {
    const result = await read(collectorFixture());
    expect(result).toEqual({ generation: "9", hubOraclePolicyId: deployment });
    await noReaders();
    expect(
      (
        await maintenance`SELECT count(*)::text AS n FROM pg_stat_activity WHERE datname = ${database}`
      )[0]!.n,
    ).toBe("1");
  },
);
it.skipIf(process.env.MIDGARD_SKIP_DB_TESTS === "1")(
  "refuses foreign deployment and an unpublished follower view before acknowledgement",
  async () => {
    await expect(read(collectorFixture(), "44".repeat(28))).rejects.toThrow(
      /refused/,
    );
    await sql`UPDATE gate_fixture SET pending_reason = 'l1_driver_recompute_pending'`;
    try {
      await expect(read(collectorFixture())).rejects.toThrow(/refused/);
    } finally {
      await sql`UPDATE gate_fixture SET pending_reason = NULL`;
    }
  },
);
it.skipIf(process.env.MIDGARD_SKIP_DB_TESTS === "1")(
  "destroys and joins an actual pending database read on native revocation",
  async () => {
    await sql.unsafe(
      `CREATE OR REPLACE FUNCTION assert_read_only() RETURNS boolean LANGUAGE plpgsql AS $$ BEGIN PERFORM pg_sleep(20); RETURN true; END $$`,
    );
    const fixture = collectorFixture();
    const sockets: ReturnType<AcceptanceReadSockets["open"]>[] = [];
    const originalOpen = AcceptanceReadSockets.prototype.open;
    const opening = vi
      .spyOn(AcceptanceReadSockets.prototype, "open")
      .mockImplementation(function (this: AcceptanceReadSockets) {
        const socket = originalOpen.call(this);
        sockets.push(socket);
        return socket;
      });
    const pending = read(fixture);
    const refusal = expect(pending).rejects.toThrow(/refused/);
    try {
      for (;;) {
        const active =
          await maintenance`SELECT count(*)::text AS n FROM pg_stat_activity
        WHERE datname = ${database} AND query LIKE 'SELECT applied_generation%' AND state = 'active'`;
        if (active[0]!.n === "1") break;
        if (Date.now() >= fixture.scope.deadlineEpochMs)
          throw new Error("fixture query did not start");
        await new Promise((resolve) => setTimeout(resolve, 10));
      }
      fixture.controller.abort();
      await refusal;
      expect(sockets.length).toBeGreaterThan(0);
      expect(sockets.every((socket) => socket.closed && socket.destroyed)).toBe(
        true,
      );
      await noReaders();
    } finally {
      opening.mockRestore();
      fixture.controller.abort();
      await pending.catch(() => {});
    }
  },
);
