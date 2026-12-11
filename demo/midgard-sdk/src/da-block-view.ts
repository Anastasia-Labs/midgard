/**
 * What a reader sees of a block's DA bytes. Every reader decodes a block
 * through `decodeDaBlockView`; the bytes carry no header and no counts a
 * reader may use. The header is the one on L1 in the block's state-queue
 * node, and a reader counts the view's lists itself.
 */
import { unwrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import {
  computeDaSha256Hash,
  DA_TRANSPORT_LIMITS,
} from "@al-ft/midgard-core/da-transport";

import { decodeDaPayload } from "./da-payload.da-payload-reader.js";
import type { DaPayloadEntry } from "./da-payload.write-cbor-argument.js";

/** A block's entries, each list sorted by key as the bytes carry it. */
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

type DecodedBlock = {
  readonly innerBytes: Buffer;
  readonly view: DaBlockView;
};

const decoded = new WeakMap<Uint8Array, Promise<DecodedBlock>>();

/**
 * One decode per buffer reference, so a fetch verifier and the reader that
 * uses the copy decode it once; a failed decode is not kept.
 */
const decode = (bytes: Uint8Array): Promise<DecodedBlock> => {
  const cached = decoded.get(bytes);
  if (cached !== undefined) return cached;
  const pending = (async (): Promise<DecodedBlock> => {
    const unwrapped = await unwrapDaPayload(bytes, {
      maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
    });
    const innerBytes = Buffer.isBuffer(unwrapped.innerBytes)
      ? unwrapped.innerBytes
      : Buffer.from(unwrapped.innerBytes);
    const body = decodeDaPayload(innerBytes).block_body;
    // The transactions-root leaves are passed through as committed: a leaf
    // that differs from the one its full bytes derive is evidence for the
    // fault-proof families that read it.
    const view: DaBlockView = {
      withdrawals: body.withdrawals,
      forced_transactions: body.forced_transactions,
      transactions: body.transactions,
      transaction_preimages: body.transaction_preimages,
      forced_transaction_preimages: body.forced_transaction_preimages,
      deposits: body.deposits,
      transition_trace: body.transition_trace,
      event_to_step: body.event_to_step,
    };
    return { innerBytes, view };
  })();
  decoded.set(bytes, pending);
  pending.catch(() => decoded.delete(bytes));
  return pending;
};

/** Decodes the bytes a DA source returned for one block. */
export const decodeDaBlockView = async (
  bytes: Uint8Array,
): Promise<DaBlockView> => (await decode(bytes)).view;

/**
 * The SHA-256 of the block's decoded payload bytes, the identity an evidence
 * record carries for the copy it was read from. It refuses bytes
 * `decodeDaBlockView` refuses.
 */
export const daBlockPayloadSha256 = async (
  bytes: Uint8Array,
): Promise<string> =>
  computeDaSha256Hash((await decode(bytes)).innerBytes).toString("hex");
