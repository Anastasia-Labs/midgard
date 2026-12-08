import type { DatabaseSync, StatementSync } from "node:sqlite";

export type ProjectionReadStmts = Readonly<{
  getMeta: StatementSync;
  selectUtxo: StatementSync;
  selectUtxosByAddressPage: StatementSync;
  selectUtxosByAddressAll: StatementSync;
  selectUndosAboveSeq: StatementSync;
  selectBlockHeadByHash: StatementSync;
  selectLatestBlockAtRank: StatementSync;
  selectTrackedBlocksAsc: StatementSync;
  selectMergedMmrCandidateBlocksAsc: StatementSync;
  selectRecentBlocksFirst: StatementSync;
  selectRecentBlocksAfter: StatementSync;
  selectBlockTxHashes: StatementSync;
  selectTxByHash: StatementSync;
  selectTxStatusByHash: StatementSync;
  selectDepositByEventId: StatementSync;
  selectWithdrawalByEventId: StatementSync;
  selectWithdrawalsByHeader: StatementSync;
  selectAddressHistory?: StatementSync;
  selectRetainedPayload: StatementSync;
  selectRetainedPayloadMeta: StatementSync;
  selectRetainedPayloadSha256: StatementSync;
}>;

export const prepareReadStmts = (
  db: DatabaseSync,
  options: Readonly<{ indexHistory: boolean }>,
): ProjectionReadStmts => ({
  getMeta: db.prepare("SELECT value FROM projection_meta WHERE key = ?"),
  selectUtxo: db.prepare("SELECT output_cbor FROM live_utxos WHERE outref = ?"),
  selectUtxosByAddressPage: db.prepare(
    `SELECT outref, address, output_cbor
      FROM live_utxos WHERE address = ? AND outref > ? ORDER BY outref ASC LIMIT ?`,
  ),
  selectUtxosByAddressAll: db.prepare(
    "SELECT outref, address, output_cbor FROM live_utxos WHERE address = ?",
  ),
  selectUndosAboveSeq: db.prepare(
    "SELECT spent_utxos, produced_outrefs FROM block_undo WHERE seq > ? ORDER BY seq DESC",
  ),
  selectBlockHeadByHash: db.prepare(
    "SELECT head_level FROM landed_blocks WHERE header_hash = ?",
  ),
  selectLatestBlockAtRank: db.prepare(
    "SELECT * FROM landed_blocks WHERE head_rank >= ? ORDER BY seq DESC LIMIT 1",
  ),
  selectTrackedBlocksAsc: db.prepare(
    "SELECT header_hash, parent_hash, utxos_root, head_level FROM landed_blocks ORDER BY seq ASC",
  ),
  selectMergedMmrCandidateBlocksAsc: db.prepare(
    `SELECT header_hash, withdrawals_root, forced_transactions_root, forced_transaction_count
      FROM landed_blocks WHERE head_rank >= 2 ORDER BY seq ASC`,
  ),
  selectRecentBlocksFirst: db.prepare(
    `SELECT * FROM landed_blocks WHERE head_rank >= ?
      ORDER BY end_time_ms DESC, header_hash DESC LIMIT ?`,
  ),
  selectRecentBlocksAfter: db.prepare(
    `SELECT * FROM landed_blocks WHERE head_rank >= ? AND (end_time_ms, header_hash) < (?, ?)
      ORDER BY end_time_ms DESC, header_hash DESC LIMIT ?`,
  ),
  selectBlockTxHashes: db.prepare(
    "SELECT tx_id FROM tx_inclusions WHERE header_hash = ? AND tx_id > ? ORDER BY tx_id ASC LIMIT ?",
  ),
  selectTxByHash: db.prepare(
    `SELECT t.header_hash, t.tx_cbor, b.head_level
      FROM tx_inclusions t JOIN landed_blocks b ON b.header_hash = t.header_hash
      WHERE t.tx_id = ?`,
  ),
  selectTxStatusByHash: db.prepare(
    `SELECT t.header_hash, b.head_level, b.head_rank
      FROM tx_inclusions t JOIN landed_blocks b ON b.header_hash = t.header_hash
      WHERE t.tx_id = ?`,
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
          `SELECT h.tx_id, t.tx_cbor FROM address_history h
            JOIN tx_inclusions t ON t.tx_id = h.tx_id
            WHERE h.address = ? AND h.tx_id > ? ORDER BY h.tx_id ASC LIMIT ?`,
        ),
      }
    : {}),
  selectRetainedPayload: db.prepare(
    "SELECT header_hash, payload_sha256, payload_cbor FROM retained_da_payloads WHERE header_hash = ?",
  ),
  selectRetainedPayloadMeta: db.prepare(
    "SELECT payload_sha256, LENGTH(payload_cbor) AS payload_bytes FROM retained_da_payloads WHERE header_hash = ?",
  ),
  selectRetainedPayloadSha256: db.prepare(
    "SELECT payload_sha256 FROM retained_da_payloads WHERE header_hash = ?",
  ),
});
