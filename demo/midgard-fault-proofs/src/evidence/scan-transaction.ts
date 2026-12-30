import {
  decodeMidgardFieldPreimage,
  deriveMidgardNativeTxFaultEvidenceIdentity,
} from "@al-ft/midgard-core";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";

import type { DecodedTransactionEntry } from "../transition-trace/reconstruct.transition-trace-reconstruction.js";
import type { CanonicalBlockTransaction } from "./canonical-block-evidence.js";

// Retaining pooled slices pins the decoder's entire allocation slab.
const retain = (bytes: Buffer) => {
  const copy = Buffer.alloc(bytes.length);
  bytes.copy(copy);
  return copy;
};

// Only the ordinary transaction's identity, fields and witness hash are
// shared across scans. No detection, verdict or proof is memoized.
const scanFields = (bytes: Uint8Array, hex: string) => {
  const {
    transactionId,
    canonical: { body, witnessSet },
    compact,
  } = deriveMidgardNativeTxFaultEvidenceIdentity(bytes);
  return {
    bytes,
    transactionId: retain(transactionId),
    hex,
    fieldPreimages: {
      0: retain(body.spendInputsPreimageCbor),
      1: retain(body.referenceInputsPreimageCbor),
      2: retain(body.outputsPreimageCbor),
      5: retain(body.mintPreimageCbor),
      7: retain(witnessSet.addrTxWitsPreimageCbor),
    },
    compact: {
      transactionWitnessSetHash: retain(compact.transactionWitnessSetHash),
    },
  };
};

type Transaction = Uint8Array | Pick<CanonicalBlockTransaction, "txCbor">;

const scanSources = new WeakMap<
  Transaction,
  {
    readonly bytes: Buffer;
    readonly hex: string;
    fields?: ReturnType<typeof scanFields>;
  }
>();

/** The hex transaction and reconstruction refer to the same ordinary
 * bytes. A caller can replace the payload or mutate the buffer in place.
 * Reuse neither representation after such a change. */
export const nativeScanFields = (input: Transaction) => {
  const source = scanSources.get(input);
  if (
    source !== undefined &&
    (!("txCbor" in input) || source.hex === input.txCbor) &&
    source.bytes.toString("hex") === source.hex
  )
    return (source.fields ??= scanFields(source.bytes, source.hex));
  const bytes = "txCbor" in input ? Buffer.from(input.txCbor, "hex") : input;
  return scanFields(
    bytes,
    Buffer.from(bytes.buffer, bytes.byteOffset, bytes.byteLength).toString(
      "hex",
    ),
  );
};

const openOutputs = <
  Material extends { fieldPreimages: { readonly [index: number]: Buffer } },
>(
  canonicalTransactionCbor: Uint8Array,
  material: Material,
) => ({
  canonicalTransactionCbor,
  material,
  outputItems: decodeMidgardFieldPreimage(material.fieldPreimages[2]!),
});

/** A transaction and its output items, opened once for every output read. */
export const openAcceptedTransaction = (input: Transaction) => {
  const material = nativeScanFields(input);
  return openOutputs(material.bytes, material);
};

export const openForcedTransaction = (bytes: Uint8Array) =>
  openOutputs(bytes, deriveMidgardForcedTxFaultEvidenceMaterial(bytes));

export type OpenedTransaction = ReturnType<
  typeof openAcceptedTransaction | typeof openForcedTransaction
>;

export const canonicalTransaction = (
  entry: DecodedTransactionEntry,
): CanonicalBlockTransaction => {
  const bytes = entry.fullTransactionCbor;
  const tx = {
    nodeTxId: entry.txId,
    txCbor: bytes.toString("hex"),
    l2TransactionSourceCbor: entry.valueBytes.toString("hex"),
  };
  const source = { bytes, hex: tx.txCbor };
  scanSources.set(tx, source);
  scanSources.set(bytes, source);
  return tx;
};
