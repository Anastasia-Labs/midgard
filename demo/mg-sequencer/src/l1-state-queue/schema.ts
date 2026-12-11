/**
 * The node's state-queue projection D-t tables:
 * - `node_l1_state_queue_outputs`: one versioned row per decoded state-queue
 *   output (root, node, or invalid) at the queue address carrying the queue
 *   policy. Closed when spent; rewound and k-deep pruned by the follower's
 *   temporal registry.
 * - `node_l1_state_queue_health`: versioned singleton-live topology health and
 *   counts (`healthy`, `reason`, `detail`, `node_count`, `policy_output_count`)
 *   updated in O(1) on standard append/merge/update/removal transitions and via
 *   a tuple-only walk otherwise.
 */
import type {
  DialectName,
  SchemaSet,
  TemporalTableSpec,
} from "@al-ft/midgard-l1-follower";

export const STATE_QUEUE_OUTPUTS_TABLE = "node_l1_state_queue_outputs";
export const STATE_QUEUE_HEALTH_TABLE = "node_l1_state_queue_health";
export const CONFIRMED_MMR_LEAVES_TABLE = "node_l1_confirmed_mmr_leaves";
export const CONFIRMED_MMR_PEAKS_TABLE = "node_l1_confirmed_mmr_peaks";

export const STATE_QUEUE_TABLES: readonly TemporalTableSpec[] = [
  {
    name: STATE_QUEUE_OUTPUTS_TABLE,
    shape: "versioned",
    startColumn: "from_slot",
    endColumn: "to_slot",
    retention: { kind: "closed_k_deep" },
  },
  {
    name: STATE_QUEUE_HEALTH_TABLE,
    shape: "versioned",
    startColumn: "from_slot",
    endColumn: "to_slot",
    retention: { kind: "closed_k_deep" },
  },
  {
    name: CONFIRMED_MMR_LEAVES_TABLE,
    shape: "append_only",
    slotColumn: "from_slot",
    retention: {
      kind: "owner",
      description:
        "retained forever so on-demand user settlement queries prove EventBlockProof against ConfirmedState.mmr_root",
    },
  },
  {
    name: CONFIRMED_MMR_PEAKS_TABLE,
    shape: "versioned",
    startColumn: "from_slot",
    endColumn: "to_slot",
    retention: { kind: "closed_k_deep" },
  },
];

const stateQueueSql = (dialect: DialectName): string => {
  const bytes = dialect === "postgres" ? "bytea" : "BLOB";
  const int8 = dialect === "postgres" ? "bigint" : "INTEGER";
  const bool = dialect === "postgres" ? "boolean" : "integer";
  return `
-- class: D-t; retention: current rows forever; closed rows once to_slot is k deep
CREATE TABLE ${STATE_QUEUE_OUTPUTS_TABLE} (
  tx_hash ${bytes} NOT NULL,
  output_index integer NOT NULL,
  kind text NOT NULL CHECK (kind IN ('root', 'node', 'invalid')),
  asset_name text,
  node_key text,
  next_key text,
  header_hash ${bytes},
  end_time_ms ${int8},
  block_time_ms ${int8},
  da_status text,
  proven_fraud text,
  utxos_root text,
  prev_utxos_root text,
  withdrawals_root text,
  forced_transactions_root text,
  event_blocks_count ${int8},
  mmr_root text,
  problems text NOT NULL,
  created_tx_index integer,
  from_slot ${int8} NOT NULL,
  to_slot ${int8},
  PRIMARY KEY (tx_hash, output_index)
);
CREATE INDEX ${STATE_QUEUE_OUTPUTS_TABLE}_from ON ${STATE_QUEUE_OUTPUTS_TABLE} (from_slot);
CREATE INDEX ${STATE_QUEUE_OUTPUTS_TABLE}_to ON ${STATE_QUEUE_OUTPUTS_TABLE} (to_slot);
CREATE INDEX ${STATE_QUEUE_OUTPUTS_TABLE}_live_kind ON ${STATE_QUEUE_OUTPUTS_TABLE} (kind) WHERE to_slot IS NULL;
CREATE INDEX ${STATE_QUEUE_OUTPUTS_TABLE}_live_key ON ${STATE_QUEUE_OUTPUTS_TABLE} (node_key) WHERE to_slot IS NULL;
CREATE INDEX ${STATE_QUEUE_OUTPUTS_TABLE}_live_tail ON ${STATE_QUEUE_OUTPUTS_TABLE} (kind) WHERE to_slot IS NULL AND next_key IS NULL;
CREATE INDEX ${STATE_QUEUE_OUTPUTS_TABLE}_live_fraud ON ${STATE_QUEUE_OUTPUTS_TABLE} (kind) WHERE to_slot IS NULL AND proven_fraud IS NOT NULL;
CREATE INDEX ${STATE_QUEUE_OUTPUTS_TABLE}_live_challenged ON ${STATE_QUEUE_OUTPUTS_TABLE} (kind) WHERE to_slot IS NULL AND da_status LIKE 'Challenged:%';
CREATE INDEX ${STATE_QUEUE_OUTPUTS_TABLE}_header ON ${STATE_QUEUE_OUTPUTS_TABLE} (header_hash);
CREATE INDEX ${STATE_QUEUE_OUTPUTS_TABLE}_block_time ON ${STATE_QUEUE_OUTPUTS_TABLE} (block_time_ms) WHERE kind = 'node';

-- class: D-t; retention: current row forever; closed rows once to_slot is k deep
CREATE TABLE ${STATE_QUEUE_HEALTH_TABLE} (
  from_slot ${int8} NOT NULL PRIMARY KEY,
  to_slot ${int8},
  healthy ${bool} NOT NULL,
  reason text,
  detail text,
  node_count integer NOT NULL,
  policy_output_count integer NOT NULL
);
CREATE INDEX ${STATE_QUEUE_HEALTH_TABLE}_to ON ${STATE_QUEUE_HEALTH_TABLE} (to_slot);

-- class: D-t; retention: forever (owner-retained; rewound by from_slot on L1 rollback)
CREATE TABLE ${CONFIRMED_MMR_LEAVES_TABLE} (
  leaf_index integer NOT NULL PRIMARY KEY,
  header_hash ${bytes} NOT NULL,
  withdrawals_root text NOT NULL,
  forced_transactions_root text NOT NULL,
  from_slot ${int8} NOT NULL
);
CREATE INDEX ${CONFIRMED_MMR_LEAVES_TABLE}_from ON ${CONFIRMED_MMR_LEAVES_TABLE} (from_slot);
CREATE INDEX ${CONFIRMED_MMR_LEAVES_TABLE}_header ON ${CONFIRMED_MMR_LEAVES_TABLE} (header_hash);

-- class: D-t; retention: current rows forever; closed rows once to_slot is k deep
CREATE TABLE ${CONFIRMED_MMR_PEAKS_TABLE} (
  peak_height integer NOT NULL,
  peak_hash text NOT NULL,
  event_blocks_count ${int8} NOT NULL,
  from_slot ${int8} NOT NULL,
  to_slot ${int8},
  PRIMARY KEY (peak_height, event_blocks_count)
);
CREATE UNIQUE INDEX ${CONFIRMED_MMR_PEAKS_TABLE}_live_height ON ${CONFIRMED_MMR_PEAKS_TABLE} (peak_height) WHERE to_slot IS NULL;
CREATE INDEX ${CONFIRMED_MMR_PEAKS_TABLE}_from ON ${CONFIRMED_MMR_PEAKS_TABLE} (from_slot);
CREATE INDEX ${CONFIRMED_MMR_PEAKS_TABLE}_to ON ${CONFIRMED_MMR_PEAKS_TABLE} (to_slot);
`;
};

export const stateQueueSchema = (dialect: DialectName): SchemaSet => ({
  namespace: STATE_QUEUE_OUTPUTS_TABLE,
  sql: stateQueueSql(dialect),
});
