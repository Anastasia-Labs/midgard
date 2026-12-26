/**
 * Which transactions an address was part of: what it was paid by and what it
 * spent. Written with the block, so a page of it costs the page alone.
 */
import {
  decodeMidgardNativeByteListPreimage,
  decodeMidgardNativeTxCanonicalEnvelopeForFaultEvidence,
  decodeMidgardSpendInputItem,
} from "@al-ft/midgard-core/codec";

import {
  extractOutputAddressFast,
  insertRows,
  type PreparedTxRow,
  type ProjectionBulkStmts,
} from "./bulk-write.js";
import type { ProjectionWriteStmts } from "./write-helpers.js";

type TxMoves = Readonly<{
  txId: Buffer;
  spentOutRefs: readonly Buffer[];
  /** The address of each output, by output index. */
  paid: readonly string[];
}>;

/** What each transaction of a replayed block spent and paid, decoded outside the write lock. */
export const readTxMoves = (
  txRows: readonly PreparedTxRow[],
): readonly TxMoves[] => {
  const addrCache = new Map<string, string>();
  return txRows.map(({ txIdBuf, txCborBuf }) => {
    const { body } =
      decodeMidgardNativeTxCanonicalEnvelopeForFaultEvidence(txCborBuf);
    return {
      txId: txIdBuf,
      spentOutRefs: decodeMidgardNativeByteListPreimage(
        body.spendInputsPreimageCbor,
      ),
      paid: decodeMidgardNativeByteListPreimage(body.outputsPreimageCbor).map(
        (output) => extractOutputAddressFast(output, addrCache),
      ),
    };
  });
};

/** `spentAddresses` gives the address of each output the block took from its parent's ledger. */
const historyRows = (
  moves: readonly TxMoves[],
  spentAddresses: ReadonlyMap<string, string>,
): (readonly [address: string, txId: Buffer])[] => {
  const paidByTx = new Map(
    moves.map(({ txId, paid }) => [txId.toString("hex"), paid]),
  );
  const rows: (readonly [string, Buffer])[] = [];
  for (const { txId, spentOutRefs, paid } of moves) {
    const addresses = new Set(paid);
    for (const outRef of spentOutRefs) {
      let address = spentAddresses.get(outRef.toString("hex"));
      if (address === undefined) {
        // Created earlier in the same block.
        const source = decodeMidgardSpendInputItem(outRef);
        address = paidByTx.get(Buffer.from(source.txId).toString("hex"))?.[
          source.outputIndex
        ];
      }
      if (address !== undefined) addresses.add(address);
    }
    for (const address of addresses) rows.push([address, txId]);
  }
  return rows;
};

export const insertAddressHistory = (
  bulk: ProjectionBulkStmts,
  stmts: ProjectionWriteStmts,
  moves: readonly TxMoves[],
  spentAddresses: ReadonlyMap<string, string>,
  seq: number,
): void => {
  const rows = historyRows(moves, spentAddresses)
    .sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0))
    .map(([address, txId]) => [address, seq, txId]);
  insertRows(
    bulk.insertAddressHistoryBatch!,
    stmts.addressHistory!.insert,
    rows,
  );
};

/** Removes a rolled-back block's rows, found from the transactions that wrote them. */
export const deleteAddressHistory = (
  stmts: ProjectionWriteStmts,
  txRows: readonly PreparedTxRow[],
  spentAddresses: ReadonlyMap<string, string>,
  seq: number,
): void => {
  const addresses = new Set(
    historyRows(readTxMoves(txRows), spentAddresses).map(
      ([address]) => address,
    ),
  );
  for (const address of addresses)
    stmts.addressHistory!.delete.run(address, seq);
};
