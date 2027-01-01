import type {
  DerivationContext,
  OutRef,
  PruneHook,
  SqlTx,
} from "@al-ft/midgard-l1-follower";

import { createdOutputCborIn } from "./reads.js";
import { WATCHER_TX_INPUTS_TABLE } from "./tables.js";

/**
 * The outputs each tx of a unit history spends and reads, as exact bytes. A
 * proof reads the history of a unit long after the txs that created those
 * outputs are pruned, so they are copied while the block that holds the tx
 * is applied: an output spent or read there was unspent until then, and the
 * creating tx of an unspent followed output is always stored. An input that
 * is not copied is therefore no output of the deployment's: it is a plain
 * one (an operator's fee coin), or one of our own wallets' from before the
 * store followed the wallet.
 *
 * Nothing here asks the node, so a store that starts any time after the
 * deployment, and reads every block as history, copies every followed output
 * too.
 */
export const recordTxInputs = async (
  { tx }: DerivationContext,
  { tx: spender }: DerivationContext["qualified"][number],
): Promise<void> => {
  for (const outRef of [...spender.inputs, ...spender.referenceInputs]) {
    const cbor = await createdOutputCborIn(tx, outRef);
    if (cbor === null) continue;
    // A block applied again after a rollback or a reset finds its rows.
    await tx.query(
      `INSERT INTO ${WATCHER_TX_INPUTS_TABLE} (tx_hash, out_tx_hash, out_index, output_cbor) VALUES (?, ?, ?, ?) ON CONFLICT DO NOTHING`,
      [spender.hash, outRef.txHash, outRef.index, cbor],
    );
  }
};

/** The copied CBOR of an input, or null. */
export const copiedInputCborIn = async (
  tx: SqlTx,
  outRef: OutRef,
): Promise<Buffer | null> => {
  const row = (
    await tx.query(
      `SELECT output_cbor FROM ${WATCHER_TX_INPUTS_TABLE} WHERE out_tx_hash = ? AND out_index = ? LIMIT 1`,
      [outRef.txHash, outRef.index],
    )
  )[0];
  return row === undefined ? null : Buffer.from(row.output_cbor as Uint8Array);
};

/**
 * Deletes the copies of txs no longer stored. A retention hook, so it waits
 * while a store reset replays: until the replay reaches them again, txs
 * whose copies are still right are not stored either.
 */
export const txInputsPruneHook: PruneHook = {
  kind: "retention",
  table: WATCHER_TX_INPUTS_TABLE,
  apply: async ({ tx }) =>
    (
      await tx.query(
        `DELETE FROM ${WATCHER_TX_INPUTS_TABLE} WHERE NOT EXISTS (SELECT 1 FROM l1_txs x WHERE x.tx_hash = ${WATCHER_TX_INPUTS_TABLE}.tx_hash) RETURNING 1 AS one`,
      )
    ).length,
};
