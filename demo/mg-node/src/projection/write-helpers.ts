import type { DatabaseSync, StatementSync } from "node:sqlite";

import {
  decodeMidgardNativeByteListPreimage,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  decodeMidgardSpendInputItem,
  decodeMidgardTxOutput,
  encodeMidgardAddressText,
  encodeMidgardSpendInputItem,
} from "@al-ft/midgard-core/codec";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

import type { LiveUtxoRow } from "./schema.js";

export type ProjectionWriteStmts = Readonly<{
  setMeta: StatementSync;
  selectUtxo: StatementSync;
  upsertUtxo: StatementSync;
  deleteUtxo: StatementSync;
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
  pruneDepositsBelowSeq: StatementSync;
  insertAddressHistory?: StatementSync;
  deleteAddressHistoryByHeader?: StatementSync;
  upsertRetainedPayload?: StatementSync;
  deleteRetainedPayloadByHeader?: StatementSync;
  pruneRetainedPayloadsBelowSeq?: StatementSync;
}>;

export const prepareWriteStmts = (
  db: DatabaseSync,
  options: Readonly<{ indexHistory: boolean; retainDaPayloads: boolean }>,
): ProjectionWriteStmts => ({
  setMeta: db.prepare(
    "INSERT OR REPLACE INTO projection_meta (key, value) VALUES (?, ?)",
  ),
  selectUtxo: db.prepare(
    "SELECT outref, address, tx_id, output_cbor, source_event_id FROM live_utxos WHERE outref = ?",
  ),
  upsertUtxo: db.prepare(
    "INSERT OR REPLACE INTO live_utxos (outref, address, tx_id, output_cbor, source_event_id) VALUES (?, ?, ?, ?, ?)",
  ),
  deleteUtxo: db.prepare("DELETE FROM live_utxos WHERE outref = ?"),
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
      header_hash, parent_hash, utxos_root, start_time_ms, end_time_ms, block_time_ms,
      l2_transaction_count, deposit_count, withdrawal_count, forced_transaction_count,
      total_event_count, head_level, head_rank, seq
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)`,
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
    "INSERT OR REPLACE INTO block_deposits (event_id, header_hash, seq) VALUES (?, ?, ?)",
  ),
  deleteDepositsByHeader: db.prepare(
    "DELETE FROM block_deposits WHERE header_hash = ?",
  ),
  pruneDepositsBelowSeq: db.prepare(
    "DELETE FROM block_deposits WHERE seq <= ?",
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
  ...(options.retainDaPayloads
    ? {
        upsertRetainedPayload: db.prepare(
          "INSERT OR REPLACE INTO retained_da_payloads (header_hash, payload_sha256, payload_cbor, seq) VALUES (?, ?, ?, ?)",
        ),
        deleteRetainedPayloadByHeader: db.prepare(
          "DELETE FROM retained_da_payloads WHERE header_hash = ?",
        ),
        pruneRetainedPayloadsBelowSeq: db.prepare(
          "DELETE FROM retained_da_payloads WHERE seq <= ?",
        ),
      }
    : {}),
});

export const depositOutRefMap = (
  depositIds: readonly string[],
): ReadonlyMap<string, Buffer> => {
  const map = new Map<string, Buffer>();
  for (const eventIdHex of depositIds) {
    try {
      const eventId = Data.from(eventIdHex, SDK.OutputReference);
      const outRefHex = encodeMidgardSpendInputItem({
        txId: Buffer.from(eventId.transactionId, "hex"),
        outputIndex: Number(eventId.outputIndex),
      }).toString("hex");
      map.set(outRefHex, Buffer.from(eventIdHex, "hex"));
    } catch {
      // Malformed deposit id cannot match any canonical outref.
    }
  }
  return map;
};

export const decodeLiveRow = (
  outRefBuf: Buffer,
  outputBuf: Buffer,
  sourceEventId: Buffer | null,
): LiveUtxoRow => {
  const input = decodeMidgardSpendInputItem(outRefBuf);
  const output = decodeMidgardTxOutput(outputBuf);
  return {
    outref: outRefBuf,
    address: encodeMidgardAddressText(output.address),
    txId: Buffer.from(input.txId),
    outputCbor: outputBuf,
    sourceEventId,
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
