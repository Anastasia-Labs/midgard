import { formatUnknownError } from "@al-ft/midgard-core";
import { decodeCanonicalTransactionLeaf } from "@al-ft/midgard-sdk/core";

import { parseHex } from "./json-file.js";
import type { NodeTransactionPayload } from "./prepare-double-spend.encode-l2-transaction-source-value.js";
import { nativeTxFromCoreCompact } from "./step-support.js";

/** Decodes a listed transaction and builds the material its inclusion proof
 * opens. Refuses bytes that do not hash to the listed id. */
export const decodeListedTransaction = (payload: NodeTransactionPayload) => {
  const nodeTxId = parseHex(payload.nodeTxId, "nodeTxId", 32);
  const txCbor = parseHex(payload.txCbor, `tx ${nodeTxId} CBOR`);
  let leaf: ReturnType<typeof decodeCanonicalTransactionLeaf>;
  try {
    leaf = decodeCanonicalTransactionLeaf(Buffer.from(txCbor, "hex"));
  } catch (cause) {
    throw new Error(
      `Failed to decode native Midgard tx ${nodeTxId}: ${formatUnknownError(cause)}`,
    );
  }
  const computed = leaf.key.toString("hex");
  if (computed !== nodeTxId) {
    throw new Error(
      `Node tx id mismatch: listed=${nodeTxId}, computed=${computed}.`,
    );
  }
  return {
    nodeTxId,
    txCbor,
    nativeTx: leaf.tx,
    nativeTxCompact: nativeTxFromCoreCompact(leaf.tx.compact),
    nativeCompactCbor: leaf.proofSource.compactCbor.toString("hex"),
    l2TransactionSourceCbor: leaf.value.toString("hex"),
  };
};
