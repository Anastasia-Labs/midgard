import type { DatabaseSync, StatementSync } from "node:sqlite";

import { HEAD_LEVEL_RANK } from "./schema.js";

export type ProjectionWriteStmts = Readonly<{
  setMeta: StatementSync;
  upsertUtxo: StatementSync;
  insertUndo: StatementSync;
  selectUndo: StatementSync;
  deleteUndo: StatementSync;
  selectSpentBelowSeq: StatementSync;
  pruneUndoBelowSeq: StatementSync;
  insertBlock: StatementSync;
  deleteBlock: StatementSync;
  updateBlockHead: StatementSync;
  selectBlockSeq: StatementSync;
  insertTx: StatementSync;
  insertTxBody: StatementSync;
  deleteTxsBySeq: StatementSync;
  selectTxBodiesBySeq: StatementSync;
  deleteTxBodiesBySeq: StatementSync;
  selectLastFinalBefore: StatementSync;
  pruneTxsBelowSeq: StatementSync;
  pruneTxBodiesBelowSeq: StatementSync;
  insertDeposit: StatementSync;
  deleteDepositsByHeader: StatementSync;
  pruneDepositsBeforeEndTime: StatementSync;
  insertWithdrawal: StatementSync;
  deleteWithdrawalsByHeader: StatementSync;
  pruneWithdrawalsBeforeEndTime: StatementSync;
  selectLiveAddress: StatementSync;
  insertForcedTx: StatementSync;
  deleteForcedTxsByHeader: StatementSync;
  pruneForcedTxs: StatementSync;
  /** Present on an archive node only. */
  addressHistory?: Readonly<{ insert: StatementSync; delete: StatementSync }>;
  insertRetainedBlob: StatementSync;
  deleteRetainedBlobsByHeader: StatementSync;
  pruneRetainedBlobsBelowSeq: StatementSync;
}>;

export const prepareWriteStmts = (
  db: DatabaseSync,
  options: Readonly<{ archive: boolean }>,
): ProjectionWriteStmts => ({
  setMeta: db.prepare(
    "INSERT OR REPLACE INTO projection_meta (key, value) VALUES (?, ?)",
  ),
  upsertUtxo: db.prepare(
    "INSERT OR REPLACE INTO live_utxos (outref, address, output_cbor, produced_seq) VALUES (?, ?, ?, ?)",
  ),
  insertUndo: db.prepare(
    "INSERT OR REPLACE INTO block_undo (header_hash, seq, spent_outrefs, produced_outrefs) VALUES (?, ?, ?, ?)",
  ),
  selectUndo: db.prepare(
    "SELECT seq, spent_outrefs, produced_outrefs FROM block_undo WHERE header_hash = ?",
  ),
  deleteUndo: db.prepare("DELETE FROM block_undo WHERE header_hash = ?"),
  selectSpentBelowSeq: db.prepare(
    "SELECT spent_outrefs FROM block_undo WHERE seq < ?",
  ),
  pruneUndoBelowSeq: db.prepare("DELETE FROM block_undo WHERE seq < ?"),
  insertBlock: db.prepare(
    `INSERT OR REPLACE INTO landed_blocks (
      header_hash, parent_hash, utxos_root, deposits_root, withdrawals_root,
      forced_transactions_root,
      start_time_ms, end_time_ms, block_time_ms,
      l2_transaction_count, deposit_count, withdrawal_count, forced_transaction_count,
      total_event_count, head_level, head_rank, seq, cardano_tx_hash
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)`,
  ),
  deleteBlock: db.prepare("DELETE FROM landed_blocks WHERE header_hash = ?"),
  updateBlockHead: db.prepare(
    "UPDATE landed_blocks SET head_level = ?, head_rank = ? WHERE header_hash = ?",
  ),
  selectBlockSeq: db.prepare(
    "SELECT seq, head_level FROM landed_blocks WHERE header_hash = ?",
  ),
  insertTx: db.prepare(
    "INSERT OR REPLACE INTO tx_inclusions (tx_id, seq) VALUES (?, ?)",
  ),
  insertTxBody: db.prepare(
    "INSERT OR REPLACE INTO tx_bodies (seq, tx_id, tx_cbor) VALUES (?, ?, ?)",
  ),
  deleteTxsBySeq: db.prepare("DELETE FROM tx_inclusions WHERE seq = ?"),
  selectTxBodiesBySeq: db.prepare(
    "SELECT tx_id, tx_cbor FROM tx_bodies WHERE seq = ?",
  ),
  deleteTxBodiesBySeq: db.prepare("DELETE FROM tx_bodies WHERE seq = ?"),
  selectLastFinalBefore: db.prepare(
    `SELECT seq, end_time_ms FROM landed_blocks WHERE end_time_ms < ? AND head_rank = ${HEAD_LEVEL_RANK.final}
      ORDER BY end_time_ms DESC, seq DESC LIMIT 1`,
  ),
  pruneTxsBelowSeq: db.prepare("DELETE FROM tx_inclusions WHERE seq <= ?"),
  pruneTxBodiesBelowSeq: db.prepare("DELETE FROM tx_bodies WHERE seq <= ?"),
  insertDeposit: db.prepare(
    "INSERT OR REPLACE INTO block_deposits (event_id, header_hash, deposit_info_cbor, end_time_ms, seq, owner, output_cbor) VALUES (?, ?, ?, ?, ?, ?, ?)",
  ),
  deleteDepositsByHeader: db.prepare(
    "DELETE FROM block_deposits WHERE header_hash = ?",
  ),
  pruneDepositsBeforeEndTime: db.prepare(
    "DELETE FROM block_deposits WHERE end_time_ms < ?",
  ),
  insertWithdrawal: db.prepare(
    "INSERT OR REPLACE INTO block_withdrawals (event_id, header_hash, withdrawal_info_cbor, end_time_ms, seq, owner, owner_address) VALUES (?, ?, ?, ?, ?, ?, ?)",
  ),
  deleteWithdrawalsByHeader: db.prepare(
    "DELETE FROM block_withdrawals WHERE header_hash = ?",
  ),
  pruneWithdrawalsBeforeEndTime: db.prepare(
    "DELETE FROM block_withdrawals WHERE end_time_ms < ?",
  ),
  selectLiveAddress: db.prepare(
    "SELECT address FROM live_utxos WHERE outref = ? AND spent_seq IS NULL",
  ),
  insertForcedTx: db.prepare(
    "INSERT OR REPLACE INTO block_forced_transactions (event_id, header_hash, inclusion_cbor, end_time_ms, seq, tx_id, applied) VALUES (?, ?, ?, ?, ?, ?, ?)",
  ),
  deleteForcedTxsByHeader: db.prepare(
    "DELETE FROM block_forced_transactions WHERE header_hash = ?",
  ),
  // The time names the rows in the index; the seq spares a later block that
  // shares it.
  pruneForcedTxs: db.prepare(
    "DELETE FROM block_forced_transactions WHERE end_time_ms <= ? AND seq <= ?",
  ),
  ...(options.archive
    ? {
        addressHistory: {
          insert: db.prepare(
            "INSERT OR REPLACE INTO address_history (address, seq, tx_id) VALUES (?, ?, ?)",
          ),
          delete: db.prepare(
            "DELETE FROM address_history WHERE address = ? AND seq = ?",
          ),
        },
      }
    : {}),
  insertRetainedBlob: db.prepare(
    "INSERT INTO retained_da_blobs (header_hash, position, header_cbor, blob_id, blob, seq) VALUES (?, ?, ?, ?, ?, ?)",
  ),
  deleteRetainedBlobsByHeader: db.prepare(
    "DELETE FROM retained_da_blobs WHERE header_hash = ?",
  ),
  pruneRetainedBlobsBelowSeq: db.prepare(
    "DELETE FROM retained_da_blobs WHERE seq <= ?",
  ),
});
