import type { DatabaseSync, StatementSync } from "node:sqlite";

import {
  decodeMidgardNativeByteListPreimage,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  decodeMidgardTxOutput,
  encodeMidgardAddressText,
  encodeMidgardSpendInputItem,
} from "@al-ft/midgard-core/codec";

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
  deleteTxsByHeader: StatementSync;
  deleteTxBodiesByHeader: StatementSync;
  selectLastFinalSeqBefore: StatementSync;
  pruneTxsBelowSeq: StatementSync;
  pruneTxBodiesBelowSeq: StatementSync;
  insertDeposit: StatementSync;
  deleteDepositsByHeader: StatementSync;
  pruneDepositsBeforeEndTime: StatementSync;
  insertWithdrawal: StatementSync;
  deleteWithdrawalsByHeader: StatementSync;
  pruneWithdrawalsBeforeEndTime: StatementSync;
  insertAddressHistory?: StatementSync;
  deleteAddressHistoryByHeader?: StatementSync;
  insertRetainedBlob: StatementSync;
  deleteRetainedBlobsByHeader: StatementSync;
  pruneRetainedBlobsBelowSeq: StatementSync;
}>;

export const prepareWriteStmts = (
  db: DatabaseSync,
  options: Readonly<{ indexHistory: boolean }>,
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
    "SELECT spent_outrefs, produced_outrefs FROM block_undo WHERE header_hash = ?",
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
      total_event_count, head_level, head_rank, seq
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)`,
  ),
  deleteBlock: db.prepare("DELETE FROM landed_blocks WHERE header_hash = ?"),
  updateBlockHead: db.prepare(
    "UPDATE landed_blocks SET head_level = ?, head_rank = ? WHERE header_hash = ?",
  ),
  selectBlockSeq: db.prepare(
    "SELECT seq, head_level FROM landed_blocks WHERE header_hash = ?",
  ),
  insertTx: db.prepare(
    "INSERT OR REPLACE INTO tx_inclusions (tx_id, header_hash, seq) VALUES (?, ?, ?)",
  ),
  insertTxBody: db.prepare(
    "INSERT OR REPLACE INTO tx_bodies (seq, tx_id, tx_cbor) VALUES (?, ?, ?)",
  ),
  deleteTxsByHeader: db.prepare(
    "DELETE FROM tx_inclusions WHERE header_hash = ?",
  ),
  deleteTxBodiesByHeader: db.prepare(
    "DELETE FROM tx_bodies WHERE seq = (SELECT seq FROM landed_blocks WHERE header_hash = ?)",
  ),
  selectLastFinalSeqBefore: db.prepare(
    `SELECT seq FROM landed_blocks WHERE end_time_ms < ? AND head_rank = ${HEAD_LEVEL_RANK.final}
      ORDER BY end_time_ms DESC, seq DESC LIMIT 1`,
  ),
  pruneTxsBelowSeq: db.prepare("DELETE FROM tx_inclusions WHERE seq <= ?"),
  pruneTxBodiesBelowSeq: db.prepare("DELETE FROM tx_bodies WHERE seq <= ?"),
  insertDeposit: db.prepare(
    "INSERT OR REPLACE INTO block_deposits (event_id, header_hash, deposit_info_cbor, end_time_ms, seq) VALUES (?, ?, ?, ?, ?)",
  ),
  deleteDepositsByHeader: db.prepare(
    "DELETE FROM block_deposits WHERE header_hash = ?",
  ),
  pruneDepositsBeforeEndTime: db.prepare(
    "DELETE FROM block_deposits WHERE end_time_ms < ?",
  ),
  insertWithdrawal: db.prepare(
    "INSERT OR REPLACE INTO block_withdrawals (event_id, header_hash, withdrawal_info_cbor, end_time_ms, seq) VALUES (?, ?, ?, ?, ?)",
  ),
  deleteWithdrawalsByHeader: db.prepare(
    "DELETE FROM block_withdrawals WHERE header_hash = ?",
  ),
  pruneWithdrawalsBeforeEndTime: db.prepare(
    "DELETE FROM block_withdrawals WHERE end_time_ms < ?",
  ),
  ...(options.indexHistory
    ? {
        insertAddressHistory: db.prepare(
          "INSERT OR IGNORE INTO address_history (address, tx_id, header_hash) VALUES (?, ?, ?)",
        ),
        deleteAddressHistoryByHeader: db.prepare(
          "DELETE FROM address_history WHERE header_hash = ?",
        ),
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

export const insertBlockEvents = (
  stmt: StatementSync,
  payloadEntries: readonly (readonly [string, string])[],
  headerHashBuf: Buffer,
  endTimeMs: number,
  seq: number,
): void => {
  for (const [eventIdHex, infoHex] of payloadEntries) {
    stmt.run(
      Buffer.from(eventIdHex, "hex"),
      headerHashBuf,
      infoHex.length > 0 ? Buffer.from(infoHex, "hex") : Buffer.alloc(0),
      endTimeMs,
      seq,
    );
  }
};

export const collectTxAddresses = (
  txIdBuf: Buffer,
  txCborBuf: Buffer,
  spentAddrByOutRef: ReadonlyMap<string, string>,
  intraOutAddr: Map<string, string>,
): ReadonlySet<string> => {
  const tx = decodeMidgardNativeTxFullFromCanonicalCbor(txCborBuf);
  const addresses = new Set<string>();
  for (const rawInput of decodeMidgardNativeByteListPreimage(
    tx.body.spendInputsPreimageCbor,
  )) {
    const refHex = rawInput.toString("hex");
    const addr = spentAddrByOutRef.get(refHex) ?? intraOutAddr.get(refHex);
    if (addr !== undefined) addresses.add(addr);
  }
  const rawOutputs = decodeMidgardNativeByteListPreimage(
    tx.body.outputsPreimageCbor,
  );
  for (let i = 0; i < rawOutputs.length; i += 1) {
    const addr = encodeMidgardAddressText(
      decodeMidgardTxOutput(rawOutputs[i]!).address,
    );
    addresses.add(addr);
    intraOutAddr.set(
      encodeMidgardSpendInputItem({ txId: txIdBuf, outputIndex: i }).toString(
        "hex",
      ),
      addr,
    );
  }
  return addresses;
};
