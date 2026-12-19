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

type RetainTransaction = Parameters<typeof transactionLeafForEvidence>[1];

type DecodedBlock = {
  readonly snapshot: Buffer;
  payloadSha256?: string;
  readonly view: Promise<DaBlockView>;
};

const decoded = new WeakMap<Uint8Array, DecodedBlock>();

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

const decode = async (
  bytes: Uint8Array,
  retain?: RetainTransaction,
): Promise<DaBlockView> => {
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
        const preimage = hex(entry.tx);
        const leaf = transactionLeafForEvidence(entry.tx, retain);
        view.transactions.push(leaf);
        view.transaction_preimages.push([leaf[0], preimage]);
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
    for (const entry of entries) Object.freeze(entry);
    Object.freeze(entries);
  }
  return Object.freeze(view);
};

// Keep the mutable transaction material out of the shared view. Only the
// caller asking for an opening observes it, during that caller's own decode.
const read = (bytes: Uint8Array, retain?: RetainTransaction): DecodedBlock => {
  const cached = decoded.get(bytes);
  if (!retain && cached?.snapshot.equals(bytes)) return cached;
  const snapshot = Buffer.from(bytes);
  const block = { snapshot, view: decode(snapshot, retain) };
  decoded.set(bytes, block);
  block.view.catch(() => {
    if (decoded.get(bytes) === block) decoded.delete(bytes);
  });
  return block;
};

/** Fetch verification and replay share a view of unchanged bytes. */
export const decodeDaBlockView = (
  bytes: Uint8Array,
  retain?: RetainTransaction,
): Promise<DaBlockView> => read(bytes, retain).view;

/** Name the exact concatenated blobs checked against the DA commitment. */
export const decodeDaBlockWithHash = async (bytes: Uint8Array) => {
  const block = read(bytes);
  const view = await block.view;
  block.payloadSha256 ??= computeDaSha256Hash(block.snapshot).toString("hex");
  return { view, payloadSha256: block.payloadSha256 };
};
