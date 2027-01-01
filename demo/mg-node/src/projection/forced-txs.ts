/** The forced transactions of a block: L1 orders it had to apply or judge invalid. */
import {
  decodeMidgardForcedTxCanonicalEnvelopeForFaultEvidence,
  encodeMidgardNativeTxCanonical,
} from "@al-ft/midgard-core/codec";
import type { FactStore } from "@al-ft/midgard-l1-follower";
import { eventKeyOfId } from "@al-ft/midgard-l1-follower/events";
import { WATCHER_UNIT_HISTORY_TABLE } from "@al-ft/midgard-replica/l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

import type { PreparedTxRow, ProjectionBlock } from "./bulk-write.js";
import { toBuffer } from "./types.js";

export type PreparedForcedTx = Readonly<{
  orderId: Buffer;
  txId: Buffer;
  applied: boolean;
  inclusionCbor: Buffer;
}>;

/** A block's verdict on a forced order; `rejection` is null when it applied the transaction. */
export type ForcedVerdict = Readonly<{
  txId: string;
  rejection: Readonly<{ code: string; detail: string | null }> | null;
}>;

export const decodeForcedVerdict = (inclusionCbor: Buffer): ForcedVerdict => {
  const { tx_id: txId, verdict } = Data.from(
    inclusionCbor.toString("hex"),
    SDK.ForcedInclusionTxV1,
  );
  if (verdict === "ForcedTxValid") return { txId, rejection: null };
  const { reason } = verdict.ForcedTxInvalid;
  const code = SDK.rejectionReasonArmOf(reason);
  return {
    txId,
    rejection: {
      code,
      detail:
        typeof reason === "string"
          ? null
          : Object.values(reason)
              .flatMap((place) => Object.entries(place))
              .map(([name, index]) => `${name}=${String(index)}`)
              .join(", "),
    },
  };
};

/**
 * Every forced order of a block, and the transactions it applied in the form
 * all other transactions are stored and served in.
 */
export const prepareForcedTxs = (
  view: Pick<
    ProjectionBlock["view"],
    "forced_transactions" | "forced_transaction_preimages"
  >,
): Readonly<{
  orders: readonly PreparedForcedTx[];
  applied: readonly PreparedTxRow[];
}> => {
  const applied: PreparedTxRow[] = [];
  // Both lists are sorted by order id and hold the same orders.
  const orders = view.forced_transactions.map(([orderId, inclusion], index) => {
    const inclusionCbor = Buffer.from(inclusion, "hex");
    const { txId, rejection } = decodeForcedVerdict(inclusionCbor);
    const order = {
      orderId: Buffer.from(orderId, "hex"),
      txId: Buffer.from(txId, "hex"),
      applied: rejection === null,
      inclusionCbor,
    };
    if (order.applied)
      applied.push({
        txIdBuf: order.txId,
        txCborBuf: encodeMidgardNativeTxCanonical({
          ...decodeMidgardForcedTxCanonicalEnvelopeForFaultEvidence(
            Buffer.from(view.forced_transaction_preimages[index]![1], "hex"),
          ),
          validity: "TxIsValid",
        }),
      });
    return order;
  });
  return { orders, applied };
};

/**
 * The Cardano transaction that posted each order, by order id (hex): the first
 * to move the order's token. Absent once the follower has dropped the order.
 */
export const readForcedOrderTxHashes = async (
  store: Pick<FactStore, "transaction">,
  forcedOrderPolicyId: string,
  orderIds: readonly Buffer[],
): Promise<ReadonlyMap<string, string>> => {
  if (orderIds.length === 0) return new Map();
  const orderIdByUnit = new Map(
    orderIds.map((orderId) => [
      forcedOrderPolicyId + eventKeyOfId(orderId).toString("hex"),
      orderId.toString("hex"),
    ]),
  );
  const rows = await store.transaction("read", (tx) =>
    tx.query(
      `SELECT unit, tx_hash FROM ${WATCHER_UNIT_HISTORY_TABLE}
        WHERE unit IN (${orderIds.map(() => "?").join(", ")})
        ORDER BY from_slot DESC`,
      [...orderIdByUnit.keys()].map((unit) => Buffer.from(unit, "hex")),
    ),
  );
  return new Map(
    rows.map((row) => [
      orderIdByUnit.get(toBuffer(row.unit).toString("hex"))!,
      toBuffer(row.tx_hash).toString("hex"),
    ]),
  );
};
