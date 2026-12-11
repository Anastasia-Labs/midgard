import {
  DA_BLOB_ID_LENGTH,
  DA_BLOB_MAX_BYTES,
  DA_BLOCK_MAX_BLOBS,
} from "@al-ft/midgard-core/da-blob";
import {
  DA_GOSSIP_SIGNATURE_LENGTH,
  DA_HEADER_HASH_LENGTH,
} from "@al-ft/midgard-core/da-transport";
import type { Pool } from "pg";

import type { PostgresStoreInstanceLock } from "./postgres.instance-lock.js";
import {
  assertNoPointBeforeL1Origin,
  type CommitteeStoreOpenChecks,
  fencedOpenTransaction,
  rebindRetirementFloor,
} from "./postgres.open-checks.js";

/**
 * A header whose L1 outcome is not settled: not recorded as merged or
 * removed. The committee writes a terminal record only once the exit is
 * final (deeper than k), so a terminal record never needs re-reading.
 */
export const UNSETTLED_HEADER_PREDICATE = `record->>'status' NOT IN ('merged', 'removed')`;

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

-- class: B; retention: one row, the member's retirement floor and certificate, kept for the store's life
CREATE TABLE IF NOT EXISTS committee_retirement_metadata (
  id integer PRIMARY KEY CHECK (id = 1),
  record jsonb NOT NULL
);

-- class: A; retention: one row per observed state-queue header, pruned with the member's signed decision for it, or with its payload, whichever goes last
CREATE TABLE IF NOT EXISTS committee_state_queue_headers (
  header_hash text PRIMARY KEY,
  record jsonb NOT NULL,
  created_at timestamptz NOT NULL DEFAULT NOW(),
  updated_at timestamptz NOT NULL DEFAULT NOW()
);

-- class: A; retention: one row, overwritten on every healthy tick
CREATE TABLE IF NOT EXISTS committee_l1_source_state (
  id integer PRIMARY KEY CHECK (id = 1),
  record jsonb NOT NULL,
  created_at timestamptz NOT NULL DEFAULT NOW(),
  updated_at timestamptz NOT NULL DEFAULT NOW()
);

-- class: B; retention: one row per decision effect, pruned with its header's signed decision, or by retirement under promise adoption
CREATE TABLE IF NOT EXISTS committee_decision_outbox (
  effect_id text PRIMARY KEY,
  header_hash text NOT NULL,
  record jsonb NOT NULL,
  created_at timestamptz NOT NULL DEFAULT NOW(),
  updated_at timestamptz NOT NULL DEFAULT NOW()
);

-- class: C; retention: RETENTION_DAYS from the manifest, and never before retention pruning allows
CREATE TABLE IF NOT EXISTS committee_da_payloads (
  header_hash text PRIMARY KEY,
  record jsonb NOT NULL,
  payload_cbor bytea,
  created_at timestamptz NOT NULL DEFAULT NOW(),
  updated_at timestamptz NOT NULL DEFAULT NOW()
);

-- class: A; retention: one row per capacity evidence key, kept until retirement
CREATE TABLE IF NOT EXISTS committee_promise_capacity_evidence (
  evidence_key text PRIMARY KEY CHECK (evidence_key ~ '^[0-9a-f]{64}$'),
  record jsonb NOT NULL
);

-- class: B; retention: one row per availability signature, the member's or a peer's, pruned with the member's signed decision for its header, or with its payload when it has none; a row of the member's own (end_time_ms set) is its signed decision
CREATE TABLE IF NOT EXISTS committee_da_signatures (
  header_hash text NOT NULL,
  commitment_digest text NOT NULL CHECK (commitment_digest ~ '^[0-9a-f]{64}$'),
  signer_index integer NOT NULL CHECK (signer_index >= 0 AND signer_index <= 255),
  record jsonb NOT NULL,
  end_time_ms bigint CHECK (end_time_ms >= 0),
  created_at timestamptz NOT NULL DEFAULT NOW(),
  updated_at timestamptz NOT NULL DEFAULT NOW(),
  block_time_ms bigint CHECK (block_time_ms >= 0),
  PRIMARY KEY (header_hash, commitment_digest, signer_index)
);

-- class: B; retention: one row per equivocation report, kept until retirement
CREATE TABLE IF NOT EXISTS committee_da_conflict_evidence (
  deployment_fingerprint text NOT NULL CHECK (deployment_fingerprint ~ '^[0-9a-f]{56}$'),
  evidence_hash text NOT NULL CHECK (evidence_hash ~ '^[0-9a-f]{64}$'),
  header_hash text NOT NULL CHECK (header_hash ~ '^[0-9a-f]{56}$'),
  commitment_digest text NOT NULL CHECK (commitment_digest ~ '^[0-9a-f]{64}$'),
  conflicting_commitment_digest text NOT NULL CHECK (conflicting_commitment_digest ~ '^[0-9a-f]{64}$'),
  CHECK (conflicting_commitment_digest > commitment_digest),
  signer_index integer NOT NULL CHECK (signer_index >= 0 AND signer_index <= 255),
  reporter_peer_id text NOT NULL CHECK (length(reporter_peer_id) > 0),
  record jsonb NOT NULL,
  created_at timestamptz NOT NULL DEFAULT NOW(),
  PRIMARY KEY (deployment_fingerprint, evidence_hash)
);

-- class: B; retention: one row per signature sent to a peer, pruned with its header
CREATE TABLE IF NOT EXISTS committee_peer_broadcasts (
  peer_id text NOT NULL,
  header_hash text NOT NULL,
  commitment_digest text NOT NULL CHECK (commitment_digest ~ '^[0-9a-f]{64}$'),
  signer_index integer NOT NULL CHECK (signer_index >= 0 AND signer_index <= 255),
  record jsonb NOT NULL,
  created_at timestamptz NOT NULL DEFAULT NOW(),
  updated_at timestamptz NOT NULL DEFAULT NOW(),
  PRIMARY KEY (peer_id, header_hash, commitment_digest, signer_index)
);

-- class: A; retention: one row per configured peer, overwritten on each health observation
CREATE TABLE IF NOT EXISTS committee_peer_health (
  peer_id text PRIMARY KEY,
  record jsonb NOT NULL,
  created_at timestamptz NOT NULL DEFAULT NOW(),
  updated_at timestamptz NOT NULL DEFAULT NOW()
);

-- class: B; retention: one row per accepted peer nonce, kept for replay protection
CREATE TABLE IF NOT EXISTS committee_peer_nonces (
  deployment_fingerprint text NOT NULL,
  signer_index integer NOT NULL CHECK (signer_index >= 0 AND signer_index <= 255),
  nonce text NOT NULL,
  record jsonb NOT NULL,
  created_at timestamptz NOT NULL DEFAULT NOW(),
  PRIMARY KEY (deployment_fingerprint, signer_index, nonce)
);

-- class: A; retention: one row per counter, forever; triggers keep it in the transaction that changes the rows it counts
CREATE TABLE IF NOT EXISTS committee_store_counts (
  name text PRIMARY KEY,
  value bigint NOT NULL CHECK (value >= 0)
);

-- class: B; retention: one row per block the member holds; deleted once its header can no longer land, or once it is past the retention horizon and its exit from the state queue is final
CREATE TABLE IF NOT EXISTS committee_blocks (
  header_hash bytea PRIMARY KEY CHECK (octet_length(header_hash) = ${DA_HEADER_HASH_LENGTH}),
  header bytea NOT NULL CHECK (octet_length(header) > 0),
  commitment bytea NOT NULL CHECK (octet_length(commitment) > 0),
  signature bytea CHECK (octet_length(signature) = ${DA_GOSSIP_SIGNATURE_LENGTH}),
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

/**
 * Indexes and triggers. The unsettled-header index serves the tick's header
 * read in O(unsettled headers). The outbox and peer-broadcast header indexes
 * serve signed-decision pruning, which deletes by header hash. The block
 * indexes serve retention, which reads held blocks oldest slot first, and
 * the unsettled ones among them; the blob-id index serves the deleting rule,
 * which asks which other blocks name a blob. The triggers
 * keep `committee_store_counts`, so the probe reads its totals without listing
 * rows.
 */
const COMMITTEE_STORE_DERIVED_SQL = `
ALTER TABLE committee_da_payloads
  ADD COLUMN IF NOT EXISTS payload_cbor bytea;

CREATE INDEX IF NOT EXISTS committee_state_queue_headers_unsettled
  ON committee_state_queue_headers (header_hash)
  WHERE ${UNSETTLED_HEADER_PREDICATE};

CREATE INDEX IF NOT EXISTS committee_decision_outbox_pending
  ON committee_decision_outbox (effect_id)
  WHERE record->>'status' = 'pending';

CREATE INDEX IF NOT EXISTS committee_da_signatures_signed_decisions
  ON committee_da_signatures (header_hash)
  WHERE end_time_ms IS NOT NULL;

CREATE INDEX IF NOT EXISTS committee_decision_outbox_header
  ON committee_decision_outbox (header_hash);

CREATE INDEX IF NOT EXISTS committee_peer_broadcasts_header
  ON committee_peer_broadcasts (header_hash);

CREATE INDEX IF NOT EXISTS committee_blocks_slot
  ON committee_blocks (block_slot);

CREATE INDEX IF NOT EXISTS committee_blocks_unsettled_slot
  ON committee_blocks (block_slot)
  WHERE NOT landed;

CREATE INDEX IF NOT EXISTS committee_block_blobs_blob
  ON committee_block_blobs (blob_id);

-- The counters move once per statement, by the rows it changed (its
-- transition tables), never once per row: a statement that deletes a
-- thousand retired rows updates each counter once, not a thousand times
-- along one row's growing version chain.
CREATE OR REPLACE FUNCTION committee_store_count_rows() RETURNS trigger
LANGUAGE plpgsql AS $$
DECLARE
  delta bigint;
BEGIN
  IF TG_OP = 'INSERT' THEN
    SELECT count(*) INTO delta FROM new_rows;
  ELSE
    SELECT -count(*) INTO delta FROM old_rows;
  END IF;
  IF delta <> 0 THEN
    UPDATE committee_store_counts SET value = value + delta
     WHERE name = TG_ARGV[0];
  END IF;
  RETURN NULL;
END
$$;

CREATE OR REPLACE FUNCTION committee_store_count_verified_payloads() RETURNS trigger
LANGUAGE plpgsql AS $$
DECLARE
  delta bigint := 0;
  changed bigint;
BEGIN
  IF TG_OP <> 'INSERT' THEN
    SELECT count(*) INTO changed FROM old_rows
     WHERE record->>'validationStatus' = 'verified';
    delta := delta - changed;
  END IF;
  IF TG_OP <> 'DELETE' THEN
    SELECT count(*) INTO changed FROM new_rows
     WHERE record->>'validationStatus' = 'verified';
    delta := delta + changed;
  END IF;
  IF delta <> 0 THEN
    UPDATE committee_store_counts SET value = value + delta
     WHERE name = 'verified_payloads';
  END IF;
  RETURN NULL;
END
$$;

CREATE OR REPLACE TRIGGER committee_state_queue_headers_count_insert
  AFTER INSERT ON committee_state_queue_headers REFERENCING NEW TABLE AS new_rows
  FOR EACH STATEMENT EXECUTE FUNCTION committee_store_count_rows('headers');
CREATE OR REPLACE TRIGGER committee_state_queue_headers_count_delete
  AFTER DELETE ON committee_state_queue_headers REFERENCING OLD TABLE AS old_rows
  FOR EACH STATEMENT EXECUTE FUNCTION committee_store_count_rows('headers');
CREATE OR REPLACE TRIGGER committee_da_signatures_count_insert
  AFTER INSERT ON committee_da_signatures REFERENCING NEW TABLE AS new_rows
  FOR EACH STATEMENT EXECUTE FUNCTION committee_store_count_rows('signatures');
CREATE OR REPLACE TRIGGER committee_da_signatures_count_delete
  AFTER DELETE ON committee_da_signatures REFERENCING OLD TABLE AS old_rows
  FOR EACH STATEMENT EXECUTE FUNCTION committee_store_count_rows('signatures');
CREATE OR REPLACE TRIGGER committee_da_payloads_verified_count_insert
  AFTER INSERT ON committee_da_payloads REFERENCING NEW TABLE AS new_rows
  FOR EACH STATEMENT EXECUTE FUNCTION committee_store_count_verified_payloads();
CREATE OR REPLACE TRIGGER committee_da_payloads_verified_count_update
  AFTER UPDATE ON committee_da_payloads REFERENCING OLD TABLE AS old_rows NEW TABLE AS new_rows
  FOR EACH STATEMENT EXECUTE FUNCTION committee_store_count_verified_payloads();
CREATE OR REPLACE TRIGGER committee_da_payloads_verified_count_delete
  AFTER DELETE ON committee_da_payloads REFERENCING OLD TABLE AS old_rows
  FOR EACH STATEMENT EXECUTE FUNCTION committee_store_count_verified_payloads();

-- Seeded once from the rows already stored; the triggers keep it after.
DO $$
BEGIN
  IF NOT EXISTS (SELECT 1 FROM committee_store_counts) THEN
    INSERT INTO committee_store_counts (name, value)
    SELECT 'headers', count(*) FROM committee_state_queue_headers
    UNION ALL
    SELECT 'verified_payloads', count(*) FROM committee_da_payloads
     WHERE record->>'validationStatus' = 'verified'
    UNION ALL
    SELECT 'signatures', count(*) FROM committee_da_signatures;
  END IF;
END
$$;
`;

/**
 * Creates the committee store schema. One multi-statement query runs in one
 * transaction on a connection the server confirms still holds the instance
 * lock: it applies whole or not at all, and an instance that lost the lock
 * runs none of it. Then the stored retirement floor is re-bound and the
 * stored points are checked against the L1 origin (`checks`), each write
 * fenced on the instance lock.
 * A refusal names its reason; the startup fails on it at once
 * (`committee_startup_failed`) and the process holds, unready, until it is
 * restarted.
 */
export const initializeCommitteeSchema = async (
  pool: Pool,
  lock: Pick<PostgresStoreInstanceLock, "assertHeldAtServer">,
  checks: CommitteeStoreOpenChecks = {},
  write: (line: string) => void = (line) => process.stderr.write(line),
): Promise<void> => {
  await fencedOpenTransaction(pool, lock, (client) =>
    client.query(
      [COMMITTEE_STORE_TABLES_SQL, COMMITTEE_STORE_DERIVED_SQL].join("\n"),
    ),
  );
  await fencedOpenTransaction(pool, lock, async (client) => {
    if (checks.l1Origin !== undefined)
      await assertNoPointBeforeL1Origin(client, checks.l1Origin);
    if (checks.retirementBinding !== undefined)
      await rebindRetirementFloor(client, checks.retirementBinding, write);
  });
};

/** The readiness probe's counter read, maintained by statement triggers. */
export const COMMITTEE_READINESS_COUNTS_SQL = `
SELECT jsonb_object_agg(name, value) AS totals
  FROM committee_store_counts`;
