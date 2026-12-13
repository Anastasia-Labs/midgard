import type { MidgardNativeTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec";
import type { DaBlockView, DaPayloadEntry } from "@al-ft/midgard-sdk/da";

import type { CountedRoot } from "./phas.js";
import type { DecodedTransactionEntry } from "./reconstruct.transition-trace-reconstruction.js";

type TransactionFields = {
  readonly raw: MidgardNativeTxFaultEvidenceMaterial;
  readonly items: readonly (readonly Buffer[])[];
};

/** One classification owns these projections. Only the frozen SDK view and
 * its leaf tuples can join the fetch, raw scans and canonical reconstruction. */
export class TransactionOpening {
  readonly material = new WeakMap<
    DaPayloadEntry,
    MidgardNativeTxFaultEvidenceMaterial
  >();
  readonly roots = new WeakMap<DaBlockView, CountedRoot>();
  readonly #fields = new WeakMap<
    DecodedTransactionEntry,
    TransactionFields & {
      readonly fullHex: string;
      readonly sourceHex: string;
    }
  >();

  retain(
    entry: DecodedTransactionEntry,
    fields: TransactionFields,
    fullHex: string,
    sourceHex: string,
  ): void {
    this.#fields.set(entry, { ...fields, fullHex, sourceHex });
  }

  // The reconstructed buffers are mutable. Compare to the original hex and
  // transfer the private material only once, to the exact reconstructed row.
  readonly take = (
    entry: DecodedTransactionEntry,
  ): TransactionFields | undefined => {
    const fields = this.#fields.get(entry);
    if (!fields) return undefined;
    this.#fields.delete(entry);
    if (
      entry.fullTransactionCbor.toString("hex") !== fields.fullHex ||
      entry.valueBytes.toString("hex") !== fields.sourceHex ||
      entry.txId !== fields.raw.transactionId.toString("hex") ||
      !entry.keyBytes.equals(fields.raw.transactionId)
    )
      return undefined;
    return fields;
  };
}
