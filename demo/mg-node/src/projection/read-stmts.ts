import type { DatabaseSync, StatementSync } from "node:sqlite";

export type ProjectionReadStmts = Readonly<{
  getMeta: StatementSync;
  selectUtxo: StatementSync;
  selectUtxosByAddressPage: StatementSync;
  selectUtxosByAddressPageAtSeq: StatementSync;
  selectBlockHeadByHash: StatementSync;
  selectLatestBlockAtRank: StatementSync;
  selectTrackedBlocksAsc: StatementSync;
  selectMergedMmrCandidateBlocksAsc: StatementSync;
  selectRecentBlocksFirst: StatementSync;
  selectRecentBlocksAfter: StatementSync;
  selectBlockTxHashes: StatementSync;
  selectTxByHash: StatementSync;
  selectTxStatusByHash: StatementSync;
  selectTxRecordsFrom: StatementSync;
  selectDepositByEventId: StatementSync;
  selectWithdrawalByEventId: StatementSync;
  selectWithdrawalsByHeader: StatementSync;
  selectAddressHistory?: StatementSync;
  selectRetainedManifest: StatementSync;
  selectRetainedBlob: StatementSync;
}>;

export const prepareReadStmts = (
  db: DatabaseSync,
  options: Readonly<{ indexHistory: boolean }>,
): ProjectionReadStmts => ({
  getMeta: db.prepare("SELECT value FROM projection_meta WHERE key = ?"),
  selectUtxo: db.prepare(
    "SELECT output_cbor FROM live_utxos WHERE outref = ? AND spent_seq IS NULL",
  ),
  selectUtxosByAddressPage: db.prepare(
    `SELECT outref, address, output_cbor
      FROM live_utxos WHERE address = ? AND outref > ? AND spent_seq IS NULL ORDER BY outref ASC LIMIT ?`,
  ),
  selectUtxosByAddressPageAtSeq: db.prepare(
    `SELECT outref, address, output_cbor FROM live_utxos
      WHERE address = ?1 AND outref > ?2 AND spent_seq IS NULL AND produced_seq <= ?4
    UNION ALL
    SELECT outref, address, output_cbor FROM live_utxos
      WHERE address = ?1 AND outref > ?2 AND spent_seq > ?4 AND produced_seq <= ?4
    ORDER BY outref ASC LIMIT ?3`,
  ),
  selectBlockHeadByHash: db.prepare(
    "SELECT head_level FROM landed_blocks WHERE header_hash = ?",
  ),
  selectLatestBlockAtRank: db.prepare(
    "SELECT * FROM landed_blocks WHERE head_rank >= ? ORDER BY seq DESC LIMIT 1",
  ),
  selectTrackedBlocksAsc: db.prepare(
    // Replay resumes at the most recent final block. Its ancestors no
    // longer have rollback data and do not belong in the tracked chain.
    `SELECT header_hash, parent_hash, utxos_root, head_level FROM landed_blocks
     WHERE seq >= COALESCE((SELECT seq FROM landed_blocks WHERE head_level = 'final'
                             ORDER BY seq DESC LIMIT 1), 0)
     ORDER BY seq ASC`,
  ),
  selectMergedMmrCandidateBlocksAsc: db.prepare(
    `SELECT header_hash, withdrawals_root, forced_transactions_root
      FROM landed_blocks WHERE head_rank >= 2 ORDER BY seq ASC`,
  ),
  // Siblings in one append share an end time. Use replay order within the
  // tie. If a suffix was removed, all surviving siblings precede its cursor.
  selectRecentBlocksFirst: db.prepare(
    `SELECT * FROM landed_blocks WHERE head_rank >= ?
      ORDER BY end_time_ms DESC, seq DESC LIMIT ?`,
  ),
  selectRecentBlocksAfter: db.prepare(
    `SELECT * FROM landed_blocks WHERE head_rank >= ? AND (end_time_ms, seq) < (?,
        COALESCE((SELECT seq FROM landed_blocks WHERE header_hash = ?),
                 (SELECT MAX(seq) + 1 FROM landed_blocks)))
      ORDER BY end_time_ms DESC, seq DESC LIMIT ?`,
  ),
  selectBlockTxHashes: db.prepare(
    "SELECT tx_id FROM tx_inclusions WHERE header_hash = ? AND tx_id > ? ORDER BY tx_id ASC LIMIT ?",
  ),
  selectTxByHash: db.prepare(
    `SELECT t.header_hash, x.tx_cbor, b.head_level
      FROM tx_inclusions t JOIN landed_blocks b ON b.header_hash = t.header_hash
      LEFT JOIN tx_bodies x ON x.seq = t.seq AND x.tx_id = t.tx_id
      WHERE t.tx_id = ?`,
  ),
  selectTxStatusByHash: db.prepare(
    `SELECT t.header_hash, b.head_level, b.head_rank
      FROM tx_inclusions t JOIN landed_blocks b ON b.header_hash = t.header_hash
      WHERE t.tx_id = ?`,
  ),
  selectTxRecordsFrom: db.prepare(
    `SELECT start_time_ms FROM landed_blocks
      WHERE seq > COALESCE((SELECT CAST(value AS INTEGER) FROM projection_meta WHERE key = 'tx_pruned_seq'), 0)
      ORDER BY seq ASC LIMIT 1`,
  ),
  selectDepositByEventId: db.prepare(
    `SELECT d.header_hash, d.deposit_info_cbor, b.head_level, b.deposits_root
      FROM block_deposits d JOIN landed_blocks b ON b.header_hash = d.header_hash
      WHERE d.event_id = ?`,
  ),
  selectWithdrawalByEventId: db.prepare(
    `SELECT w.header_hash, w.withdrawal_info_cbor, b.head_level, b.withdrawals_root
      FROM block_withdrawals w JOIN landed_blocks b ON b.header_hash = w.header_hash
      WHERE w.event_id = ?`,
  ),
  selectWithdrawalsByHeader: db.prepare(
    `SELECT event_id, withdrawal_info_cbor
      FROM block_withdrawals WHERE header_hash = ? ORDER BY event_id ASC`,
  ),
  ...(options.indexHistory
    ? {
        selectAddressHistory: db.prepare(
          `SELECT h.tx_id, x.tx_cbor FROM address_history h
            JOIN tx_inclusions t ON t.tx_id = h.tx_id
            JOIN tx_bodies x ON x.seq = t.seq AND x.tx_id = t.tx_id
            WHERE h.address = ? AND h.tx_id > ? ORDER BY h.tx_id ASC LIMIT ?`,
        ),
      }
    : {}),
  selectRetainedManifest: db.prepare(
    "SELECT header_cbor, blob_id, length(blob) AS byte_length FROM retained_da_blobs WHERE header_hash = ? ORDER BY position",
  ),
  selectRetainedBlob: db.prepare(
    "SELECT blob FROM retained_da_blobs WHERE blob_id = ? LIMIT 1",
  ),
});
