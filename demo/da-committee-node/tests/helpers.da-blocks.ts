import { Trie } from "@aiken-lang/merkle-patricia-forestry";
import {
  DaBlobCutter,
  type DaCutList,
  type DaEntry,
  encodeDaBlob,
  encodeDaEntry,
} from "@al-ft/midgard-core/da-blob";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import { type Constr, Data as LucidData } from "@lucid-evolution/lucid";
import { expect } from "vitest";

import { type BlobCheckResult, checkBlob } from "../src/da/blob-check.js";
import {
  type BlockCheckReasonCode,
  BlockCheckRefusal,
  type ScratchRootBuilder,
} from "../src/da/block-check.js";
import { computeDaPayloadRoots } from "../src/da/payload.verify-da-payload-against-header.js";

const bytes = (hex: string): Buffer => Buffer.from(hex, "hex");

/** `check` rejects with a `BlockCheckRefusal` of `reasonCode`. */
export const expectBlockRefusal = async (
  check: Promise<string>,
  reasonCode: BlockCheckReasonCode,
): Promise<void> => {
  const refusal = await check.then(
    () => undefined,
    (error: unknown) => error,
  );
  expect(refusal).toBeInstanceOf(BlockCheckRefusal);
  expect((refusal as BlockCheckRefusal).reasonCode).toBe(reasonCode);
};

const INDEFINITE_LIST_HEAD = "9f";
const LIST_HEAD_ONE_BYTE_LENGTH = "98";
const LIST_HEAD_SHORT_LENGTH_MAX = 23;

/** The constructor `hex` encodes with its fields under a definite-length
 * list head: it decodes to the same value, which encodes back under the
 * indefinite head, so it is not that value's canonical encoding. */
export const definiteFields = (hex: string): string => {
  const { fields } = LucidData.from(hex) as Constr<unknown>;
  if (hex.slice(4, 6) !== INDEFINITE_LIST_HEAD) {
    throw new Error("expected a constructor with an indefinite field list");
  }
  const head =
    fields.length <= LIST_HEAD_SHORT_LENGTH_MAX
      ? (0x80 + fields.length).toString(16)
      : `${LIST_HEAD_ONE_BYTE_LENGTH}${fields.length.toString(16).padStart(2, "0")}`;
  return `${hex.slice(0, 4)}${head}${hex.slice(6, -2)}`;
};

const keyValue = (
  kind: "withdrawal" | "deposit" | "transitionStep" | "eventToStep",
  entries: readonly SDKDa.DaPayloadEntry[],
): DaEntry[] =>
  entries.map(([key, value]) => ({
    kind,
    key: bytes(key),
    value: bytes(value),
  }));

/** Today's payload body as blob entries: a normal transaction as its bytes
 * alone, a forced transaction with its submission beside its leaf. The two
 * validation-trace members have no entry kind. */
export const payloadEntries = (body: SDKDa.DaPayloadBody): DaEntry[] => {
  const forcedSubmissions = new Map(body.forced_transaction_preimages);
  return [
    ...body.transaction_preimages.map(
      ([, tx]): DaEntry => ({ kind: "transaction", tx: bytes(tx) }),
    ),
    ...keyValue("withdrawal", body.withdrawals),
    ...keyValue("deposit", body.deposits),
    ...body.forced_transactions.map(
      ([key, value]): DaEntry => ({
        kind: "forcedTransaction",
        key: bytes(key),
        value: bytes(value),
        tx: bytes(forcedSubmissions.get(key)!),
      }),
    ),
    ...keyValue("transitionStep", body.transition_trace),
    ...keyValue("eventToStep", body.event_to_step),
  ];
};

/** Cuts `entries` with the sequencer's cutter, closing a blob after every
 * `entriesPerBlob` entries as a block mark would. */
export const cutBlobs = async (
  entries: readonly DaEntry[],
  entriesPerBlob: number,
): Promise<Buffer[]> => {
  const cutter = new DaBlobCutter();
  const lists: DaCutList[] = [];
  const keep = (list: DaCutList | undefined) => {
    if (list !== undefined) lists.push(list);
  };
  for (const [index, entry] of entries.entries()) {
    keep(cutter.append(encodeDaEntry(entry)));
    if ((index + 1) % entriesPerBlob === 0) keep(cutter.close());
  }
  keep(cutter.close());
  if (lists.length === 0) lists.push(cutter.closeOrEmpty());
  return Promise.all(lists.map(({ inner }) => encodeDaBlob(inner)));
};

/** The entry count that opens a BuildScratchRoot request. */
export const requestCount = (request: Uint8Array): number =>
  Buffer.from(request).readUInt32LE(0);

export const checkBlobs = (
  blobs: readonly Uint8Array[],
): Promise<BlobCheckResult[]> => Promise.all(blobs.map(checkBlob));

/** The phas root of one BuildScratchRoot request from the JavaScript trie the
 * member builds today's roots with. It does not look for a repeated key. */
export const jsTrieRoot: ScratchRootBuilder = async (payload) => {
  const request = Buffer.from(
    payload.buffer,
    payload.byteOffset,
    payload.byteLength,
  );
  const count = request.readUInt32LE(0);
  if (count === 0) return SDK.EMPTY_MERKLE_TREE_ROOT;
  const leaves: { key: Buffer; value: Buffer }[] = [];
  let offset = 4;
  const field = () => {
    const length = request.readUInt32LE(offset);
    const value = request.subarray(offset + 4, offset + 4 + length);
    offset += 4 + length;
    return value;
  };
  for (let index = 0; index < count; index += 1) {
    leaves.push({ key: field(), value: field() });
  }
  return Buffer.from((await Trie.fromList(leaves)).hash).toString("hex");
};

export const encodeHeader = (header: SDK.Header): Buffer =>
  bytes(LucidData.to(header, SDK.Header));

/** `payload`'s header with the six roots today's member computes from the
 * payload's members. */
export const headerOverPayload = async (
  payload: SDKDa.DaPayload,
): Promise<SDK.Header> => {
  const roots = await computeDaPayloadRoots(payload);
  return {
    ...payload.block_body.header,
    transactionsRoot: roots.transactionsRoot,
    withdrawalsRoot: roots.withdrawalsRoot,
    depositsRoot: roots.depositsRoot,
    forcedTransactionsRoot: roots.forcedTransactionsRoot,
    transitionTraceRoot: roots.transitionTraceRoot,
    eventToStepRoot: roots.eventToStepRoot,
  };
};

/** `payload` with `body` merged into its block body. */
export const withBody = (
  payload: SDKDa.DaPayload,
  body: Partial<SDKDa.DaPayloadBody>,
): SDKDa.DaPayload => ({
  ...payload,
  block_body: { ...payload.block_body, ...body },
});

/** A block of `payload`'s members under the header today's member would
 * compute for them, cut every `entriesPerBlob` entries and checked per blob. */
export const blockOverPayload = async (
  payload: SDKDa.DaPayload,
  entriesPerBlob: number,
) => {
  const header = await headerOverPayload(payload);
  const blobs = await cutBlobs(
    payloadEntries(payload.block_body),
    entriesPerBlob,
  );
  return {
    header,
    headerBytes: encodeHeader(header),
    blobs,
    results: await checkBlobs(blobs),
  };
};

/** One blob holding only `entries`. */
export const blobOf = async (entries: readonly DaEntry[]): Promise<Buffer> =>
  (await cutBlobs(entries, entries.length + 1))[0]!;
