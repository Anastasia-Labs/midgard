import type { FactStore, SqlRow, SqlTx } from "@al-ft/midgard-l1-follower";
import type { OutRef, Provider, UTxO } from "@lucid-evolution/lucid";

import { stateQueueNodeOf } from "./queue-derivation.js";
import { COMMITTEE_QUEUE_TABLE } from "./queue-table.js";

const UNSPENT = `SELECT tx_hash, output_index, next_key, datum FROM ${COMMITTEE_QUEUE_TABLE} WHERE spent_slot IS NULL AND`;
// Through the queue table's index on header hashes.
const NODE = `${UNSPENT} header_hash = ? AND kind = 'node'`;
// Through the queue table's index on the rows that are not nodes.
const ROOT = `${UNSPENT} kind = 'root'`;

const outRefOf = (row: SqlRow): OutRef => ({
  txHash: Buffer.from(row.tx_hash as Uint8Array).toString("hex"),
  outputIndex: Number(row.output_index),
});

const nextKeyOf = (row: SqlRow | undefined): string | null =>
  typeof row?.next_key === "string" ? row.next_key : null;

/** The previous header hash in a node row's datum; the table has no column for it. */
const previousHeaderHashOf = (row: SqlRow): string | null =>
  stateQueueNodeOf(Buffer.from(row.datum as Uint8Array).toString("hex"))?.header
    .prevHeaderHash ?? null;

const nodesOf = (tx: SqlTx, headerHash: string | null): Promise<SqlRow[]> =>
  headerHash === null ? Promise.resolve([]) : tx.query(NODE, [headerHash]);

/**
 * The references of the unspent queue outputs a challenge of `headerHash`
 * needs, each read by key in one read transaction: the challenged node by its
 * header hash, the root, the node before and the node after. The node before
 * is the root when the root links to the challenged node, and otherwise the
 * node of the previous header hash in the challenged node's datum; the node
 * after is the one the challenged node links to. With no challenged node, the
 * root alone.
 */
const challengeQueueOutRefs = (
  store: Pick<FactStore, "transaction">,
  headerHash: string,
): Promise<OutRef[]> =>
  store.transaction("read", async (tx) => {
    const challenged = await nodesOf(tx, headerHash);
    const root = await tx.query(ROOT);
    const node = challenged[0];
    if (node === undefined) return root.map(outRefOf);
    const before =
      nextKeyOf(root[0]) === headerHash
        ? []
        : await nodesOf(tx, previousHeaderHashOf(node));
    const after = await nodesOf(tx, nextKeyOf(node));
    return [...challenged, ...root, ...before, ...after].map(outRefOf);
  });

/**
 * The unspent state-queue outputs a challenge of `headerHash` needs
 * (`SDK.daAvailabilityChallengeSnapshotFromUtxos`): the challenged node, the
 * root, the node before and the node after. Their references are read from
 * the follower's queue table by key; the outputs come from `provider`, the
 * follower's, which answers each from its output table by primary key and
 * leaves out one spent since.
 */
export const readChallengeQueueOutputs = async (
  store: Pick<FactStore, "transaction">,
  provider: Pick<Provider, "getUtxosByOutRef">,
  headerHash: string,
): Promise<UTxO[]> => {
  const outRefs = await challengeQueueOutRefs(store, headerHash);
  return outRefs.length === 0 ? [] : provider.getUtxosByOutRef(outRefs);
};
