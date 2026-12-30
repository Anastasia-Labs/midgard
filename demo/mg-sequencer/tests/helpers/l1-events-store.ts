/**
 * Follower stores carrying the node event projection, on SQLite (memory)
 * or a fresh Postgres database of the workspace test cluster, and a driver
 * that feeds them a simulated chain.
 */
import { randomBytes } from "node:crypto";

import {
  applyChainSyncEvent,
  type DialectName,
  type FactStore,
  type FollowerProjection,
  openPostgresFactStore,
  openSqliteFactStore,
  projectionStoreOptions,
  type TrackedSet,
} from "@al-ft/midgard-l1-follower";
import {
  type ForkRunOptions,
  SIM_ORIGIN,
  SimChain,
  type SimTx,
  simUniverse,
} from "@al-ft/midgard-l1-follower/testing";
import { SqlClient } from "@effect/sql";
import { PgClient } from "@effect/sql-pg";
import { Effect, ManagedRuntime, Redacted } from "effect";

import { TEST_DATABASE_PREFIX } from "../test-env.js";

const admin = {
  host: process.env.POSTGRES_HOST ?? "127.0.0.1",
  port: Number(process.env.POSTGRES_PORT ?? "5433"),
  user: process.env.POSTGRES_USER ?? "postgres",
  password: process.env.POSTGRES_PASSWORD ?? "postgres",
};

const databaseUrl = (name: string): string =>
  `postgresql://${admin.user}:${admin.password}@${admin.host}:${String(admin.port)}/${name}`;

const resetPublicSchema = (name: string): Promise<void> =>
  Effect.runPromise(
    Effect.provide(
      Effect.flatMap(SqlClient.SqlClient, (sql) =>
        sql.unsafe(
          "SET client_min_messages = warning; DROP SCHEMA public CASCADE; CREATE SCHEMA public;",
        ),
      ),
      PgClient.layer({
        host: admin.host,
        port: admin.port,
        username: admin.user,
        password: Redacted.make(admin.password),
        database: name,
        maxConnections: 1,
      }),
    ),
  ).then(() => undefined);

type PooledDatabase = {
  readonly name: string;
  readonly url: string;
  inUse: boolean;
};

/**
 * Worker-scoped Postgres databases named under the worktree's test prefix.
 * Reuses idle databases across sequential scenarios via `DROP SCHEMA public
 * CASCADE; CREATE SCHEMA public;` instead of churning `CREATE DATABASE` /
 * `DROP DATABASE WITH (FORCE)` per scenario, while allocating additional
 * databases whenever a test holds multiple stores open concurrently.
 */
export const testDatabases = () => {
  const pool: PooledDatabase[] = [];
  const prefix = TEST_DATABASE_PREFIX.toLowerCase().replace(
    /[^a-z0-9_]/gu,
    "_",
  );
  let adminRuntime:
    | ManagedRuntime.ManagedRuntime<
        PgClient.PgClient | SqlClient.SqlClient,
        unknown
      >
    | undefined;
  const getAdmin = () => {
    adminRuntime ??= ManagedRuntime.make(
      PgClient.layer({
        host: admin.host,
        port: admin.port,
        username: admin.user,
        password: Redacted.make(admin.password),
        database: "postgres",
        maxConnections: 1,
      }),
    );
    return adminRuntime;
  };
  const adminSql = (statement: string): Promise<void> =>
    getAdmin()
      .runPromise(
        Effect.flatMap(SqlClient.SqlClient, (sql) => sql.unsafe(statement)),
      )
      .then(() => undefined);
  const findIdleWithoutConnections = async (): Promise<
    PooledDatabase | undefined
  > => {
    if (pool.length === 0) return undefined;
    const active = await getAdmin().runPromise(
      Effect.flatMap(
        SqlClient.SqlClient,
        (sql) =>
          sql<{ readonly datname: string }>`
            SELECT DISTINCT datname
            FROM pg_stat_activity
            WHERE datname IN ${sql.in(pool.map((entry) => entry.name))}
              AND pid <> pg_backend_pid()
          `,
      ),
    );
    const activeNames = new Set(active.map((row) => row.datname));
    return pool.find((entry) => !activeNames.has(entry.name));
  };

  return {
    create: async (): Promise<string> => {
      const idle =
        pool.find((entry) => !entry.inUse) ??
        (await findIdleWithoutConnections());
      if (idle !== undefined) {
        idle.inUse = true;
        await resetPublicSchema(idle.name);
        return idle.url;
      }
      const name = `${prefix}_ev_${randomBytes(5).toString("hex")}`;
      await adminSql(`CREATE DATABASE ${name}`);
      const url = databaseUrl(name);
      pool.push({ name, url, inUse: true });
      return url;
    },
    release: (url: string): void => {
      const entry = pool.find((candidate) => candidate.url === url);
      if (entry !== undefined) entry.inUse = false;
    },
    dropAll: async (): Promise<void> => {
      const toDrop = pool.splice(0);
      try {
        await Promise.all(
          toDrop.map(({ name }) =>
            adminSql(`DROP DATABASE IF EXISTS ${name} WITH (FORCE)`),
          ),
        );
      } finally {
        const runtime = adminRuntime;
        adminRuntime = undefined;
        await runtime?.dispose();
      }
    },
  };
};

const wrapPooledStoreClose = (
  store: FactStore,
  databases: ReturnType<typeof testDatabases>,
  url: string,
): FactStore => {
  const close = store.close.bind(store);
  return {
    ...store,
    close: async () => {
      try {
        await close();
      } finally {
        databases.release(url);
      }
    },
  };
};

/** Opens a Postgres FactStore backed by a pooled test database whose slot is
 * released back for schema-reset reuse as soon as the store closes. */
export const openPooledPostgres =
  (databases: ReturnType<typeof testDatabases>): ForkRunOptions["open"] =>
  async (optionsFor): Promise<FactStore> => {
    const url = await databases.create();
    const store = openPostgresFactStore({
      ...optionsFor("postgres"),
      connection: { connectionString: url },
    });
    return wrapPooledStoreClose(store, databases, url);
  };

const EMPTY: TrackedSet = {
  addresses: new Set(),
  paymentCredentials: new Set(),
  policies: new Set(),
};

export type StoreOpener = (
  projections: readonly FollowerProjection[],
  k: number,
) => Promise<FactStore>;

/** Opens (and starts) a store of `dialect` with `projections` plugged in. */
export const storeOpener = (
  dialect: DialectName,
  databases: ReturnType<typeof testDatabases>,
): StoreOpener => {
  return async (projections, k) => {
    const options = projectionStoreOptions(
      projections,
      { securityParameter: k, trackedSet: EMPTY },
      dialect,
    );
    let store: FactStore;
    if (dialect === "sqlite") {
      store = openSqliteFactStore({ ...options, path: ":memory:" });
    } else {
      const url = await databases.create();
      store = wrapPooledStoreClose(
        openPostgresFactStore({
          ...options,
          connection: { connectionString: url },
        }),
        databases,
        url,
      );
    }
    const started = await store.start();
    if (started.kind !== "ready")
      throw new Error(`store start: ${JSON.stringify(started)}`);
    return store;
  };
};

/** A simulated chain from SIM_ORIGIN that feeds every event to `store`. */
export class ChainDriver {
  readonly chain: SimChain;

  constructor(
    readonly store: FactStore,
    tracked: TrackedSet,
  ) {
    this.chain = new SimChain(simUniverse(), SIM_ORIGIN, tracked);
  }

  async init(): Promise<void> {
    const init = await this.store.initialize(SIM_ORIGIN);
    if (init.kind !== "initialized")
      throw new Error(`initialize: ${init.kind}`);
  }

  /** Appends a block of `txs`; returns its tx hashes. */
  async forward(txs: readonly SimTx[]): Promise<readonly Buffer[]> {
    const { event, encoded } = this.chain.forward(txs);
    const result = await applyChainSyncEvent(this.store, event);
    if (result.result.kind !== "applied")
      throw new Error(
        `apply: ${JSON.stringify(result.result, (_, v: unknown) => (typeof v === "bigint" ? v.toString() : v))}`,
      );
    return encoded.txHashes;
  }

  async backward(depth: number): Promise<void> {
    const result = await applyChainSyncEvent(
      this.store,
      this.chain.backward(depth),
    );
    if (result.result.kind !== "rewound")
      throw new Error(`rewind: ${result.result.kind}`);
  }

  get tip() {
    return this.chain.tip;
  }
}
