import {
  midgardFieldItemWidthIsLegal,
  type MidgardNativeTxFaultEvidenceMaterial,
} from "@al-ft/midgard-core/codec";
import type { DaBlockView, DaPayloadEntry } from "@al-ft/midgard-sdk/da";

import type { CountedRoot } from "./phas.js";
import type { DecodedTransactionEntry } from "./reconstruct.transition-trace-reconstruction.js";

type TransactionFields = {
  readonly spends: readonly Buffer[];
  readonly created: readonly Buffer[];
  readonly references: readonly Buffer[];
  readonly redeemerCount: number;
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
      readonly transactionId: Buffer;
      readonly fullHex: string;
      readonly sourceHex: string;
    }
  >();

  retain(
    entry: DecodedTransactionEntry,
    transactionId: Buffer,
    items: readonly (readonly Buffer[])[],
    fullHex: string,
    sourceHex: string,
  ): void {
    // Replay accepts a serialized credential as well as a raw observer
    // hash. Only the latter opens the on-chain fixed-width field.
    if (items[3]!.some((item) => !midgardFieldItemWidthIsLegal(3, item.length)))
      return;
    this.#fields.set(entry, {
      transactionId,
      fullHex,
      sourceHex,
      spends: items[0]!,
      created: items[2]!,
      references: items[1]!,
      redeemerCount: items[8]!.length,
    });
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
      entry.txId !== fields.transactionId.toString("hex") ||
      !entry.keyBytes.equals(fields.transactionId)
    )
      return undefined;
    return fields;
  };
}
