/**
 * The transactions-root leaf value of a normal transaction. It is a pure
 * function of the transaction's full canonical bytes, so the block builder,
 * the DA committee and every reader derive the same leaf from the same bytes.
 */
import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  deriveMidgardNativeTxProofSource,
  type MidgardNativeTxFull,
} from "@al-ft/midgard-core/codec";
import { validateMidgardConsensusTx } from "@al-ft/midgard-core/consensus-validation";
import { aikenSerialisedPlutusDataCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import { Data as LucidData } from "@lucid-evolution/lucid";

import { L2TransactionSource } from "./ledger-state.confirmed-state-next-header-protocol-version.js";

/**
 * The transaction-root value of `tx`, which must be the canonical decode of
 * transaction bytes that `validateMidgardConsensusTx` accepted under the V1
 * profile; `encodeTransactionRootValue` is that path from the bytes.
 */
export const encodeValidatedTransactionRootValue = (
  tx: MidgardNativeTxFull,
): Buffer => {
  const source = deriveMidgardNativeTxProofSource(tx);
  const value: L2TransactionSource = {
    tx_id: computeMidgardNativeTxId(tx).toString("hex"),
    source: {
      compact_cbor: source.compactCbor.toString("hex"),
      witness_set_compact_cbor: source.witnessSetCompactCbor.toString("hex"),
      field_preimage_lengths_cbor:
        source.fieldPreimageLengthsCbor.toString("hex"),
    },
  };
  return Buffer.from(
    aikenSerialisedPlutusDataCbor(LucidData.to(value, L2TransactionSource)),
    "hex",
  );
};

export const encodeTransactionRootValue = (txCanonicalCbor: Buffer): Buffer => {
  const tx = decodeMidgardNativeTxFullFromCanonicalCbor(txCanonicalCbor);
  const violation = validateMidgardConsensusTx(tx, txCanonicalCbor.length);
  if (violation !== null) {
    throw new Error(
      `Refusing transaction outside the exact canonical V1 consensus profile: ${violation.code} ${violation.featureId} ${violation.detail}`,
    );
  }
  return encodeValidatedTransactionRootValue(tx);
};
