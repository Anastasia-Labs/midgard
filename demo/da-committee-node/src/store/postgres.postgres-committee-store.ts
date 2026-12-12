import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import { Pool } from "pg";

import { HeldBlocks } from "./held-blocks.js";
import {
  PostgresStoreInstanceLock,
  type PostgresStoreInstanceLockEvents,
} from "./postgres.instance-lock.js";
import {
  fencedTransaction,
  initializeCommitteeSchema,
} from "./postgres.schema.js";

/** One deployment and one follower writer per committee database. */
export class PostgresCommitteeStore {
  private constructor(
    private readonly pool: Pool,
    readonly instanceLock: PostgresStoreInstanceLock,
  ) {}

  /** Holds the instance lock for this store's lifetime; refuses another live holder. */
  static async open(
    databaseUrl: string,
    options: PostgresStoreInstanceLockEvents = {},
  ): Promise<PostgresCommitteeStore> {
    const parsed = new URL(databaseUrl);
    if (parsed.protocol !== "postgres:" && parsed.protocol !== "postgresql:") {
      throw new Error(
        "DA_COMMITTEE_DATABASE_URL must be a postgres:// or postgresql:// URL",
      );
    }
    const instanceLock = await PostgresStoreInstanceLock.acquire(
      databaseUrl,
      options,
    );
    const pool = new Pool({
      connectionString: databaseUrl,
      max: 10,
    });
    // Idle connection loss is re-emitted here and would crash the node unhandled.
    // The pool discards that client; the next query reconnects.
    pool.on("error", (error) => {
      process.stderr.write(
        `${JSON.stringify({ event: "committee_store_pool_error", error: error.message })}\n`,
      );
    });
    const store = new PostgresCommitteeStore(pool, instanceLock);
    try {
      await initializeCommitteeSchema(pool, instanceLock);
    } catch (error) {
      await store.close().catch(() => undefined);
      throw error;
    }
    return store;
  }

  heldBlocks(blobs: DaBlobStore): HeldBlocks {
    return new HeldBlocks(this.pool, blobs, this.instanceLock);
  }

  async close(): Promise<void> {
    try {
      await this.pool.end();
    } finally {
      await this.instanceLock.release();
    }
  }

  async initDeployment(hubOraclePolicyId: string): Promise<void> {
    return fencedTransaction(this.pool, this.instanceLock, async (client) => {
      const result = await client.query<{
        readonly hub_oracle_policy_id: string;
      }>(
        `WITH inserted AS (
           INSERT INTO committee_deployment (id, hub_oracle_policy_id)
           VALUES (1, $1)
           ON CONFLICT (id) DO NOTHING
           RETURNING hub_oracle_policy_id
         )
         SELECT hub_oracle_policy_id FROM inserted
         UNION ALL
         SELECT hub_oracle_policy_id FROM committee_deployment WHERE id = 1`,
        [hubOraclePolicyId],
      );
      const recorded =
        result.rows[0]?.hub_oracle_policy_id ??
        (
          await client.query<{ readonly hub_oracle_policy_id: string }>(
            "SELECT hub_oracle_policy_id FROM committee_deployment WHERE id = 1",
          )
        ).rows[0]?.hub_oracle_policy_id;
      if (recorded !== hubOraclePolicyId) {
        throw new Error(
          `stale_deployment_state_requires_fresh_redeploy: stored hubOraclePolicyId=${recorded ?? "missing"}, configured hubOraclePolicyId=${hubOraclePolicyId}; refusing to reuse stale committee node state; perform an explicit fresh redeploy/reset before deleting local committee node state.`,
        );
      }
    });
  }

  async getDeployment(): Promise<
    Readonly<{ hubOraclePolicyId: string }> | undefined
  > {
    const result = await this.pool.query<{
      readonly hub_oracle_policy_id: string;
    }>("SELECT hub_oracle_policy_id FROM committee_deployment WHERE id = 1");
    const row = result.rows[0];
    return row === undefined
      ? undefined
      : { hubOraclePolicyId: row.hub_oracle_policy_id };
  }
}
