import * as MempoolInclusionsDB from "./mempoolInclusions.js";
import { clearTable } from "./utils/common.js";
import * as Tx from "./utils/tx.js";

export const tableName = "processed_mempool";

/** Every pending (unmarked) processed-mempool row, oldest first. */
export const retrieve = MempoolInclusionsDB.retrievePendingEntries(tableName);

/**
 * Retrieves pending processed-mempool transaction CBOR by transaction hash.
 */
export const retrieveTxCborByHash = (txHash: Buffer) =>
  MempoolInclusionsDB.retrievePendingValue(tableName, txHash);

export const retrieveTxCborsByHashes = (
  txHashes: Buffer[] | readonly Buffer[],
) => MempoolInclusionsDB.retrievePendingValues(tableName, txHashes);

export const clearTxs = (txHashes: Buffer[]) =>
  Tx.delMultiple(tableName, txHashes);

export const clear = clearTable(tableName);
