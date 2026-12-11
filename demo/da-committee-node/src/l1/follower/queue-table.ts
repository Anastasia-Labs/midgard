import type {
  DialectName,
  RetentionPins,
  SchemaSet,
  TemporalTableSpec,
} from "@al-ft/midgard-l1-follower";

/**
 * The committee's D-t table on the L1 follower: one row per
 * state-queue output the follower has seen on the current chain, versioned
 * by the slot that created it and the slot that spent it. The landed queue at
 * any point P is the rows live at P, so the follower's generated rewind (drop
 * rows created after the intersection, reopen rows spent after it) is the
 * whole of the committee's rollback handling.
 */
export const COMMITTEE_QUEUE_TABLE = "committee_queue_outputs";

export const COMMITTEE_SCHEMA_NAMESPACE = "committee-l1";

export const COMMITTEE_PINNED_TXS_TABLE = "committee_l1_pinned_txs";

/** The follower's block and tx pins the committee registers. */
export const COMMITTEE_RETENTION_PINS: RetentionPins = {
  blocks: [
    // A kept queue row keeps the blocks that created and spent it.
    { table: COMMITTEE_QUEUE_TABLE, column: "created_slot" },
    { table: COMMITTEE_QUEUE_TABLE, column: "spent_slot" },
  ],
  txs: [{ table: COMMITTEE_PINNED_TXS_TABLE, column: "tx_hash" }],
};

export const COMMITTEE_QUEUE_TABLE_SPEC: TemporalTableSpec = {
  name: COMMITTEE_QUEUE_TABLE,
  shape: "versioned",
  startColumn: "created_slot",
  endColumn: "spent_slot",
  retention: { kind: "closed_k_deep" },
};

const committeeSql = (dialect: DialectName): string => {
  const bytes = dialect === "postgres" ? "bytea" : "BLOB";
  const int8 = dialect === "postgres" ? "bigint" : "INTEGER";
  return `
-- class: D-t; retention: current rows forever; closed rows once spent_slot is k deep
CREATE TABLE ${COMMITTEE_QUEUE_TABLE} (
  tx_hash ${bytes} NOT NULL,
  output_index integer NOT NULL,
  kind text NOT NULL,
  asset_name text,
  node_key text,
  next_key text,
  header_hash text,
  da_commitment text,
  da_status text,
  end_time_ms ${int8},
  problems text NOT NULL,
  datum ${bytes},
  created_slot ${int8} NOT NULL,
  created_height ${int8} NOT NULL,
  created_tx_index integer NOT NULL,
  spent_slot ${int8},
  block_time_ms ${int8},
  PRIMARY KEY (tx_hash, output_index)
);
CREATE INDEX ${COMMITTEE_QUEUE_TABLE}_created ON ${COMMITTEE_QUEUE_TABLE} (created_slot);
CREATE INDEX ${COMMITTEE_QUEUE_TABLE}_spent ON ${COMMITTEE_QUEUE_TABLE} (spent_slot);
CREATE INDEX ${COMMITTEE_QUEUE_TABLE}_header ON ${COMMITTEE_QUEUE_TABLE} (header_hash);
CREATE INDEX ${COMMITTEE_QUEUE_TABLE}_live ON ${COMMITTEE_QUEUE_TABLE} (created_slot) WHERE spent_slot IS NULL;
-- The root rows and the rows the node could not decode: the responder finds
-- the root here, and retention asks here whether an undecodable row is stored.
CREATE INDEX ${COMMITTEE_QUEUE_TABLE}_not_node ON ${COMMITTEE_QUEUE_TABLE} (kind) WHERE kind <> 'node';

-- class: B; retention: the responder releases each pin when its journal forgets the transaction
CREATE TABLE ${COMMITTEE_PINNED_TXS_TABLE} (
  tx_hash ${bytes} PRIMARY KEY
);
`;
};

/**
 * The committee's follower schema. Production creates it on Postgres, in
 * the committee store's database; the SQLite dialect exists for the fork
 * simulator.
 */
export const committeeSchema = (dialect: DialectName): SchemaSet => ({
  namespace: COMMITTEE_SCHEMA_NAMESPACE,
  sql: committeeSql(dialect),
});
