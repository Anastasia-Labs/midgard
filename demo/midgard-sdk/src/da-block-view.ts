/**
 * What a reader sees of a block's DA bytes. Every reader decodes a block
 * through `decodeDaBlockView`; the bytes carry no header and no counts a
 * reader may use. The header is the one on L1 in the block's state-queue
 * node, and a reader counts the view's lists itself.
 */
import { decodeDaBlob, splitDaBlockBytes } from "@al-ft/midgard-core/da-blob";
import { computeDaSha256Hash } from "@al-ft/midgard-core/da-transport";

import { transactionLeafForEvidence } from "./transaction-root-value.js";

export type DaPayloadEntry = [key: string, value: string];

/** Every list is sorted by key, independently of the order of the blobs. */
export type DaBlockView = {
  readonly withdrawals: readonly DaPayloadEntry[];
  readonly forced_transactions: readonly DaPayloadEntry[];
  /** Transactions-root leaves keyed by transaction id. */
  readonly transactions: readonly DaPayloadEntry[];
  readonly transaction_preimages: readonly DaPayloadEntry[];
  readonly forced_transaction_preimages: readonly DaPayloadEntry[];
  readonly deposits: readonly DaPayloadEntry[];
  readonly transition_trace: readonly DaPayloadEntry[];
  readonly event_to_step: readonly DaPayloadEntry[];
};

const decoded = new WeakMap<Uint8Array, Promise<DaBlockView>>();

const hex = (bytes: Uint8Array): string =>
  Buffer.isBuffer(bytes)
    ? bytes.toString("hex")
    : Buffer.from(bytes.buffer, bytes.byteOffset, bytes.byteLength).toString(
        "hex",
      );

const lists = {
  withdrawal: "withdrawals",
  forcedTransaction: "forced_transactions",
  deposit: "deposits",
  transitionStep: "transition_trace",
  eventToStep: "event_to_step",
} as const;

const decode = async (bytes: Uint8Array): Promise<DaBlockView> => {
  const view: Record<keyof DaBlockView, DaPayloadEntry[]> = {
    withdrawals: [],
    forced_transactions: [],
    transactions: [],
    transaction_preimages: [],
    forced_transaction_preimages: [],
    deposits: [],
    transition_trace: [],
    event_to_step: [],
  };
  // Release each decompressed blob before opening the next one.
  for (const blob of splitDaBlockBytes(bytes)) {
    for (const entry of await decodeDaBlob(blob)) {
      if (entry.kind === "transaction") {
        const leaf = transactionLeafForEvidence(entry.tx);
        view.transactions.push(leaf);
        view.transaction_preimages.push([leaf[0], hex(entry.tx)]);
      } else {
        const key = hex(entry.key);
        view[lists[entry.kind]].push([key, hex(entry.value)]);
        if (entry.kind === "forcedTransaction") {
          view.forced_transaction_preimages.push([key, hex(entry.tx)]);
        }
      }
    }
  }
  for (const entries of Object.values(view)) {
    entries.sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0));
  }
  return view;
};

/** Fetch verification and replay share a decode of the same buffer. */
export const decodeDaBlockView = (bytes: Uint8Array): Promise<DaBlockView> => {
  const cached = decoded.get(bytes);
  if (cached !== undefined) return cached;
  const pending = decode(bytes);
  decoded.set(bytes, pending);
  pending.catch(() => decoded.delete(bytes));
  return pending;
};

/** Name the exact concatenated blobs checked against the DA commitment. */
export const daBlockPayloadSha256 = async (
  bytes: Uint8Array,
): Promise<string> => {
  await decodeDaBlockView(bytes);
  return computeDaSha256Hash(bytes).toString("hex");
};
