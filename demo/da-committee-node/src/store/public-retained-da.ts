import { statSync } from "node:fs";
import { join } from "node:path";

import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import { Pool } from "pg";

import { heldBlockManifest } from "./held-block-manifest.js";

/** The complete storage authority of the standalone public listener. */
export type PublicRetainedDaStore = {
  close(): Promise<void>;
  /** The manifest of the held block with this header hash, as a member
   * answers `manifest-by-header` for it, or `undefined`. */
  getBlockManifest(headerHash: Uint8Array): Promise<Buffer | undefined>;
  /** Whether some held block lists the blob. */
  isHeldBlob(blobId: Uint8Array): Promise<boolean>;
};

export type PublicRetainedDaPoolClient = {
  query<T extends Record<string, unknown> = Record<string, unknown>>(
    query: string,
    values?: readonly unknown[],
  ): Promise<{ readonly rows: readonly T[] }>;
  release(): void;
};

export type PublicRetainedDaPool = {
  connect(): Promise<PublicRetainedDaPoolClient>;
  end(): Promise<void>;
};

export type PublicRetainedDaPoolFactory = (options: {
  readonly databaseUrl: string;
}) => PublicRetainedDaPool;

type HeldBlockRow = {
  readonly header: Buffer;
  readonly blob_id: Buffer | null;
  readonly byte_length: number | null;
};

/**
 * A database-only, read-only adapter. It never initializes schema or shares
 * the committee process's mutable store credentials. Every query runs in an
 * explicit PostgreSQL READ ONLY transaction, and startup verifies that the
 * configured role has SELECT but no DML privilege on each exposed table,
 * and no privilege at all on any other table in the database.
 */
export class PostgresPublicRetainedDaStore implements PublicRetainedDaStore {
  private constructor(
    private readonly pool: PublicRetainedDaPool,
    private readonly deploymentFingerprint: string,
  ) {}

  static async open({
    databaseUrl,
    expectedRole,
    deploymentFingerprint,
    poolFactory = defaultPublicRetainedDaPoolFactory,
  }: {
    readonly databaseUrl: string;
    readonly expectedRole: string;
    /** The deployment the served manifests name. */
    readonly deploymentFingerprint: string;
    readonly poolFactory?: PublicRetainedDaPoolFactory;
  }): Promise<PostgresPublicRetainedDaStore> {
    const parsed = new URL(databaseUrl);
    if (parsed.protocol !== "postgres:" && parsed.protocol !== "postgresql:") {
      throw new Error(
        "DA_PUBLIC_RETAINED_DA_DATABASE_URL must be a postgres:// or postgresql:// URL",
      );
    }
    const store = new PostgresPublicRetainedDaStore(
      poolFactory({ databaseUrl }),
      deploymentFingerprint,
    );
    try {
      await store.assertReadOnlyRole(expectedRole);
      return store;
    } catch (error) {
      await store.close();
      throw error;
    }
  }

  async close(): Promise<void> {
    await this.pool.end();
  }

  async getBlockManifest(headerHash: Uint8Array): Promise<Buffer | undefined> {
    const rows = await this.withReadOnlyTransaction(
      async (client) =>
        (
          await client.query<HeldBlockRow>(
            `SELECT b.header, l.blob_id, l.byte_length
               FROM committee_blocks b
               LEFT JOIN committee_block_blobs l ON l.header_hash = b.header_hash
              WHERE b.header_hash = $1
              ORDER BY l.position`,
            [headerHash],
          )
        ).rows,
    );
    const first = rows[0];
    return first === undefined
      ? undefined
      : heldBlockManifest(this.deploymentFingerprint, {
          header: first.header,
          blobs: rows.flatMap((row) =>
            row.blob_id === null || row.byte_length === null
              ? []
              : [{ blobId: row.blob_id, byteLength: row.byte_length }],
          ),
        });
  }

  async isHeldBlob(blobId: Uint8Array): Promise<boolean> {
    return this.withReadOnlyTransaction(async (client) => {
      const result = await client.query<{ readonly held: boolean }>(
        "SELECT EXISTS (SELECT 1 FROM committee_block_blobs WHERE blob_id = $1) AS held",
        [blobId],
      );
      return result.rows[0]?.held === true;
    });
  }

  private async assertReadOnlyRole(expectedRole: string): Promise<void> {
    await this.withReadOnlyTransaction(async (client) => {
      const result = await client.query<{
        readonly current_user: string;
        readonly session_user: string;
        readonly rolsuper: boolean;
        readonly rolbypassrls: boolean;
        readonly rolcreaterole: boolean;
        readonly rolcreatedb: boolean;
        readonly rolreplication: boolean;
        readonly privileged_membership: boolean;
        readonly broad_role_membership: boolean;
        readonly blocks_select: boolean;
        readonly blocks_write: boolean;
        readonly block_blobs_select: boolean;
        readonly block_blobs_write: boolean;
        readonly other_table_access: boolean;
      }>(`
        SELECT current_user,
               session_user,
               role.rolsuper,
               role.rolbypassrls,
               role.rolcreaterole,
               role.rolcreatedb,
               role.rolreplication,
               EXISTS (
                 SELECT 1
                 FROM pg_roles granted
                 WHERE (granted.rolsuper
                        OR granted.rolbypassrls
                        OR granted.rolcreaterole
                        OR granted.rolcreatedb
                        OR granted.rolreplication)
                   AND pg_has_role(current_user, granted.oid, 'member')
               ) AS privileged_membership,
               pg_has_role(current_user, 'pg_read_all_data', 'member')
                 OR pg_has_role(current_user, 'pg_write_all_data', 'member')
                 OR pg_has_role(current_user, 'pg_monitor', 'member') AS broad_role_membership,
               has_table_privilege(current_user, 'committee_blocks', 'SELECT') AS blocks_select,
               has_table_privilege(current_user, 'committee_blocks', 'INSERT, UPDATE, DELETE, TRUNCATE') AS blocks_write,
               has_table_privilege(current_user, 'committee_block_blobs', 'SELECT') AS block_blobs_select,
               has_table_privilege(current_user, 'committee_block_blobs', 'INSERT, UPDATE, DELETE, TRUNCATE') AS block_blobs_write,
               EXISTS (
                 SELECT 1
                 FROM pg_class relation
                 JOIN pg_namespace namespace ON namespace.oid = relation.relnamespace
                 WHERE relation.relkind IN ('r', 'p', 'v', 'm', 'f')
                   AND namespace.nspname <> 'information_schema'
                   AND namespace.nspname NOT LIKE 'pg\\_%'
                   AND NOT (namespace.nspname = 'public'
                            AND relation.relname IN ('committee_blocks', 'committee_block_blobs'))
                   AND (has_any_column_privilege(current_user, relation.oid, 'SELECT, INSERT, UPDATE, REFERENCES')
                        OR has_table_privilege(current_user, relation.oid, 'DELETE, TRUNCATE, TRIGGER'))
               ) AS other_table_access
        FROM pg_roles role
        WHERE role.rolname = current_user
      `);
      const access = result.rows[0];
      if (
        access === undefined ||
        access.current_user !== expectedRole ||
        access.session_user !== expectedRole ||
        access.rolsuper ||
        access.rolbypassrls ||
        access.rolcreaterole ||
        access.rolcreatedb ||
        access.rolreplication ||
        access.privileged_membership ||
        access.broad_role_membership ||
        !access.blocks_select ||
        !access.block_blobs_select ||
        access.blocks_write ||
        access.block_blobs_write ||
        access.other_table_access
      ) {
        throw new Error(
          "DA public retained-DA database role must be the configured SELECT-only role for the committee_blocks and committee_block_blobs tables, with no privilege on any other table",
        );
      }
    });
  }

  private async withReadOnlyTransaction<T>(
    operation: (client: PublicRetainedDaPoolClient) => Promise<T>,
  ): Promise<T> {
    const client = await this.pool.connect();
    try {
      await client.query("BEGIN READ ONLY");
      const result = await operation(client);
      await client.query("COMMIT");
      return result;
    } catch (error) {
      await client.query("ROLLBACK").catch(() => undefined);
      throw error;
    } finally {
      client.release();
    }
  }
}

/**
 * The committee member's blob files, for reading only. Opening a
 * `DaBlobStore` creates its root and `pending/` when they are missing; this
 * process must not, so a root without the `pending/` directory a member
 * creates when it opens the store is refused before the store is opened.
 */
export const openPublicRetainedDaBlobs = (
  root: string,
): Pick<DaBlobStore, "read"> => {
  if (
    statSync(join(root, "pending"), {
      throwIfNoEntry: false,
    })?.isDirectory() !== true
  ) {
    throw new Error(
      `DA_PUBLIC_RETAINED_DA_BLOB_STORE_PATH ${root} is not a blob directory a committee member has opened: it has no pending/ directory`,
    );
  }
  return new DaBlobStore(root);
};

const defaultPublicRetainedDaPoolFactory: PublicRetainedDaPoolFactory = ({
  databaseUrl,
}): PublicRetainedDaPool => {
  const pool = new Pool({
    connectionString: databaseUrl,
    max: 4,
  });
  // An idle client that loses its connection (a server restart, an
  // administrator's terminate) is re-emitted here; unhandled, it would crash
  // the reader. The pool discards that client and the next query reconnects.
  pool.on("error", (error) => {
    process.stderr.write(
      `${JSON.stringify({ event: "public_retained_da_pool_error", error: error.message })}\n`,
    );
  });
  return pool as unknown as PublicRetainedDaPool;
};
