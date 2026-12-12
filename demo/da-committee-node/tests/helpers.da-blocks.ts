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
import { Effect } from "effect";
import { expect } from "vitest";

import { type BlobCheckResult, checkBlob } from "../src/da/blob-check.js";
import {
  type BlockCheckReasonCode,
  BlockCheckRefusal,
} from "../src/da/block-check.js";

export type FixtureBody = SDKDa.DaBlockView & { readonly header: SDK.Header };
export type FixturePayload = { readonly block_body: FixtureBody };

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
export const payloadEntries = (body: FixtureBody): DaEntry[] => {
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

export { jsTrieRoot } from "./js-trie-root.js";
export const encodeHeader = (header: SDK.Header): Buffer =>
  bytes(LucidData.to(header, SDK.Header));

/** Build the six counted roots independently of the native member checks. */
const countedRoot = async (
  domain: SDK.RootDomain,
  entries: readonly SDKDa.DaPayloadEntry[],
) => {
  if (entries.length === 0) return SDK.EMPTY_MERKLE_TREE_ROOT;
  const trie = await Trie.fromList(
    entries.map(([key, value]) => ({ key: bytes(key), value: bytes(value) })),
  );
  return Effect.runPromise(
    SDK.commitCountedRootProgram({
      domain,
      phasRoot: Buffer.from(trie.hash).toString("hex"),
      count: BigInt(entries.length),
    }),
  );
};

export const headerOverPayload = async ({
  block_body: body,
}: FixturePayload): Promise<SDK.Header> => ({
  ...body.header,
  transactionsRoot: await countedRoot(
    SDK.ROOT_DOMAINS.transactionsV1,
    body.transactions,
  ),
  withdrawalsRoot: await countedRoot(
    SDK.ROOT_DOMAINS.withdrawals,
    body.withdrawals,
  ),
  depositsRoot: await countedRoot(SDK.ROOT_DOMAINS.deposits, body.deposits),
  forcedTransactionsRoot: await countedRoot(
    SDK.ROOT_DOMAINS.forcedTransactionsV1,
    body.forced_transactions,
  ),
  transitionTraceRoot: await countedRoot(
    SDK.ROOT_DOMAINS.transitionTrace,
    body.transition_trace,
  ),
  eventToStepRoot: await countedRoot(
    SDK.ROOT_DOMAINS.eventToStep,
    body.event_to_step,
  ),
});

/** `payload` with `body` merged into its block body. */
export const withBody = (
  payload: FixturePayload,
  body: Partial<FixtureBody>,
): FixturePayload => ({
  ...payload,
  block_body: { ...payload.block_body, ...body },
});

/** A block of `payload`'s members under the header today's member would
 * compute for them, cut every `entriesPerBlob` entries and checked per blob. */
export const blockOverPayload = async (
  payload: FixturePayload,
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
