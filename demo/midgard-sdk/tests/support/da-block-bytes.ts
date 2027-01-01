import {
  concatDaBlobs,
  cutDaEntryLists,
  type DaEntry,
  encodeDaEntryList,
} from "@al-ft/midgard-core/da-blob";
import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import {
  type Header,
  transactionLeafForEvidence,
} from "@al-ft/midgard-sdk/core";
import type { DaPayloadEntry } from "@al-ft/midgard-sdk/da";

/** A keyed entry: its key and its value, in hex. */
export type DaBlockEntry = readonly [key: string, value: string];

/** An ordinary transaction: its id and its full canonical bytes, in hex. */
export type DaBlockTransaction = Readonly<{ id: string; tx: string }>;

/** A forced transaction: its order key, its committed value and its bytes. */
export type DaBlockForcedTransaction = Readonly<{
  key: string;
  value: string;
  tx: string;
}>;

/** A block, as a test states it. Each list keeps the order it is given. */
export type DaBlock = Readonly<{
  header: Header;
  transactions?: readonly DaBlockTransaction[];
  withdrawals?: readonly DaBlockEntry[];
  deposits?: readonly DaBlockEntry[];
  forcedTransactions?: readonly DaBlockForcedTransaction[];
  transitionTrace?: readonly DaBlockEntry[];
  eventToStep?: readonly DaBlockEntry[];
}>;

/** How the payload is wrapped; the identity envelope unless a test says. */
export type DaBlockWrap = Readonly<{
  mode: "identity" | "zstd";
  zstdLevel?: number;
}>;

export const daBlockTransactionLeaf = (tx: string): string =>
  transactionLeafForEvidence(Buffer.from(tx, "hex"))[1];

function* entries(block: DaBlock): Generator<DaEntry> {
  for (const { tx } of block.transactions ?? []) {
    yield { kind: "transaction", tx: Buffer.from(tx, "hex") };
  }
  for (const [kind, list] of [
    ["withdrawal", block.withdrawals],
    ["deposit", block.deposits],
    ["transitionStep", block.transitionTrace],
    ["eventToStep", block.eventToStep],
  ] as const) {
    for (const [key, value] of list ?? []) {
      yield {
        kind,
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      };
    }
  }
  for (const { key, value, tx } of block.forcedTransactions ?? []) {
    yield {
      kind: "forcedTransaction",
      key: Buffer.from(key, "hex"),
      value: Buffer.from(value, "hex"),
      tx: Buffer.from(tx, "hex"),
    };
  }
}

/** The entries in key order, as a block's lists are committed. */
export const sortedByKey = (
  entries: readonly DaPayloadEntry[],
): DaPayloadEntry[] =>
  [...entries].sort(([left], [right]) =>
    left < right ? -1 : left > right ? 1 : 0,
  );

/** Inner entry list for a single-blob fixture. */
export const encodeDaBlock = (block: DaBlock): Buffer =>
  encodeDaEntryList([...entries(block)]);

/** A complete block, including the envelopes of all its blobs. */
export const daBlockEnvelope = async (
  block: DaBlock,
  wrap: DaBlockWrap = { mode: "identity" },
): Promise<Buffer> =>
  concatDaBlobs(
    await Promise.all(
      Array.from(cutDaEntryLists(entries(block)), (inner) =>
        wrapDaPayload(inner, wrap),
      ),
    ),
  );
