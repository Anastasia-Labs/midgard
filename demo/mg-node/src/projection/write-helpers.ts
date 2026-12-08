import type { DatabaseSync, StatementSync } from "node:sqlite";

import {
  decodeMidgardNativeByteListPreimage,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  decodeMidgardTxOutput,
  encodeMidgardAddressText,
  encodeMidgardSpendInputItem,
} from "@al-ft/midgard-core/codec";

import type { LiveUtxoRow } from "./schema.js";

export type ProjectionWriteStmts = Readonly<{
  setMeta: StatementSync;
  upsertUtxo: StatementSync;
  deleteUtxo: StatementSync;
  deleteUtxoReturning: StatementSync;
  insertUndo: StatementSync;
  selectUndo: StatementSync;
  deleteUndo: StatementSync;
  pruneUndoBelowSeq: StatementSync;
  insertBlock: StatementSync;
  deleteBlock: StatementSync;
  updateBlockHead: StatementSync;
  selectBlockSeq: StatementSync;
  insertTx: StatementSync;
  deleteTxsByHeader: StatementSync;
  pruneTxsBelowSeq: StatementSync;
  insertDeposit: StatementSync;
  deleteDepositsByHeader: StatementSync;
  pruneDepositsBeforeEndTime: StatementSync;
  insertWithdrawal: StatementSync;
  deleteWithdrawalsByHeader: StatementSync;
  pruneWithdrawalsBeforeEndTime: StatementSync;
  insertAddressHistory?: StatementSync;
  deleteAddressHistoryByHeader?: StatementSync;
  upsertRetainedPayload: StatementSync;
  deleteRetainedPayloadByHeader: StatementSync;
  pruneRetainedPayloadsBelowSeq: StatementSync;
}>;

export const prepareWriteStmts = (
  db: DatabaseSync,
  options: Readonly<{ indexHistory: boolean }>,
): ProjectionWriteStmts => ({
  setMeta: db.prepare(
    "INSERT OR REPLACE INTO projection_meta (key, value) VALUES (?, ?)",
  ),
  upsertUtxo: db.prepare(
    "INSERT OR REPLACE INTO live_utxos (outref, address, output_cbor) VALUES (?, ?, ?)",
  ),
  deleteUtxo: db.prepare("DELETE FROM live_utxos WHERE outref = ?"),
  deleteUtxoReturning: db.prepare(
    "DELETE FROM live_utxos WHERE outref = ? RETURNING outref, address, output_cbor",
  ),
  insertUndo: db.prepare(
    "INSERT OR REPLACE INTO block_undo (header_hash, seq, spent_utxos, produced_outrefs) VALUES (?, ?, ?, ?)",
  ),
  selectUndo: db.prepare(
    "SELECT spent_utxos, produced_outrefs FROM block_undo WHERE header_hash = ?",
  ),
  deleteUndo: db.prepare("DELETE FROM block_undo WHERE header_hash = ?"),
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
    "INSERT OR REPLACE INTO tx_inclusions (tx_id, header_hash, tx_cbor, seq) VALUES (?, ?, ?, ?)",
  ),
  deleteTxsByHeader: db.prepare(
    "DELETE FROM tx_inclusions WHERE header_hash = ?",
  ),
  pruneTxsBelowSeq: db.prepare("DELETE FROM tx_inclusions WHERE seq <= ?"),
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
  upsertRetainedPayload: db.prepare(
    "INSERT OR REPLACE INTO retained_da_payloads (header_hash, payload_sha256, payload_cbor, seq) VALUES (?, ?, ?, ?)",
  ),
  deleteRetainedPayloadByHeader: db.prepare(
    "DELETE FROM retained_da_payloads WHERE header_hash = ?",
  ),
  pruneRetainedPayloadsBelowSeq: db.prepare(
    "DELETE FROM retained_da_payloads WHERE seq <= ?",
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

export const decodeLiveRow = (
  outRefBuf: Buffer,
  outputBuf: Buffer,
): LiveUtxoRow => {
  const output = decodeMidgardTxOutput(outputBuf);
  return {
    outref: outRefBuf,
    address: encodeMidgardAddressText(output.address),
    outputCbor: outputBuf,
  };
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
