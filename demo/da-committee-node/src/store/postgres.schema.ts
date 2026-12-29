import {
  DA_BLOB_ID_LENGTH,
  DA_BLOB_MAX_BYTES,
  DA_BLOCK_MAX_BLOBS,
} from "@al-ft/midgard-core/da-blob";
import {
  DA_GOSSIP_SIGNATURE_LENGTH,
  DA_HEADER_HASH_LENGTH,
} from "@al-ft/midgard-core/da-transport";
import type { Pool, PoolClient } from "pg";

import type { PostgresStoreInstanceLock } from "./postgres.instance-lock.js";
/**
 * The committee store's tables, each with its class and retention rule
 * (`lintSchema`). The store applies this itself when it opens,
 * idempotently; the follower's `applySchemas` never runs it, so
 * `follower reset --to-origin` (which deletes the catalogued A, D-t and D-x
 * tables) never reaches a committee store row.
 */
export const COMMITTEE_STORE_TABLES_SQL = `
-- class: B; retention: one row for the deployment's life, written once
CREATE TABLE IF NOT EXISTS committee_deployment (
  id integer PRIMARY KEY CHECK (id = 1),
  hub_oracle_policy_id text NOT NULL CHECK (hub_oracle_policy_id ~ '^[0-9a-f]{56}$'),
  created_at timestamptz NOT NULL DEFAULT NOW(),
  updated_at timestamptz NOT NULL DEFAULT NOW()
);

-- class: B; retention: one row per block the member holds; deleted once its header can no longer land, or once it is past the retention horizon and its exit from the state queue is final
CREATE TABLE IF NOT EXISTS committee_blocks (
  header_hash bytea PRIMARY KEY CHECK (octet_length(header_hash) = ${DA_HEADER_HASH_LENGTH}),
  header bytea NOT NULL CHECK (octet_length(header) > 0),
  commitment bytea NOT NULL CHECK (octet_length(commitment) > 0),
  signature bytea CHECK (octet_length(signature) = ${DA_GOSSIP_SIGNATURE_LENGTH}),
  signed_block_time_ms bigint CHECK ((signature IS NULL) = (signed_block_time_ms IS NULL) AND (signed_block_time_ms IS NULL OR signed_block_time_ms >= 0)),
  block_slot bigint NOT NULL CHECK (block_slot >= 0),
  landed boolean NOT NULL
);

-- class: B; retention: one row per blob of a held block, deleted with the block's row
CREATE TABLE IF NOT EXISTS committee_block_blobs (
  header_hash bytea NOT NULL REFERENCES committee_blocks ON DELETE CASCADE,
  position smallint NOT NULL CHECK (position >= 0 AND position < ${DA_BLOCK_MAX_BLOBS}),
  blob_id bytea NOT NULL CHECK (octet_length(blob_id) = ${DA_BLOB_ID_LENGTH}),
  byte_length integer NOT NULL CHECK (byte_length >= 1 AND byte_length <= ${DA_BLOB_MAX_BYTES}),
  PRIMARY KEY (header_hash, position)
);
`;

const COMMITTEE_STORE_DERIVED_SQL = `
CREATE INDEX IF NOT EXISTS committee_blocks_slot
  ON committee_blocks (block_slot);

CREATE INDEX IF NOT EXISTS committee_blocks_unsettled_slot
  ON committee_blocks (block_slot)
  WHERE NOT landed;

CREATE INDEX IF NOT EXISTS committee_block_blobs_blob
  ON committee_block_blobs (blob_id);

`;

/**
 * A block may share a file with any header. Serialize holds, the follower's
 * retention step and file releases from before the first reference read to
 * commit. This lock leaves serving and ordinary reads free to proceed.
 */
export const LOCK_BLOCK_WRITES =
  "LOCK TABLE committee_blocks IN SHARE ROW EXCLUSIVE MODE";

/**
 * Runs `run` in one transaction on a connection the server confirms still
 * holds the store's instance lock.
 */
export const fencedTransaction = async <T>(
  pool: Pool,
  lock: Pick<PostgresStoreInstanceLock, "assertHeldAtServer">,
  run: (client: PoolClient) => Promise<T>,
  writesBlocks = false,
): Promise<T> => {
  const client = await pool.connect();
  try {
    await client.query(writesBlocks ? `BEGIN; ${LOCK_BLOCK_WRITES}` : "BEGIN");
    await lock.assertHeldAtServer(client);
    const result = await run(client);
    await client.query("COMMIT");
    return result;
  } catch (error) {
    await client.query("ROLLBACK").catch(() => undefined);
    throw error;
  } finally {
    client.release();
  }
};

export const initializeCommitteeSchema = async (
  pool: Pool,
  lock: Pick<PostgresStoreInstanceLock, "assertHeldAtServer">,
): Promise<void> => {
  await fencedTransaction(pool, lock, (client) =>
    client.query(
      [COMMITTEE_STORE_TABLES_SQL, COMMITTEE_STORE_DERIVED_SQL].join("\n"),
    ),
  );
};
