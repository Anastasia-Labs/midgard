import { createHash } from "node:crypto";
import { readFileSync } from "node:fs";

import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import {
  type DaBlock,
  type DaBlockEntry,
  daBlockEnvelope,
  encodeDaBlock,
} from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  DA_PAYLOAD_VERSION,
  type DaBlockView,
  type DaPayloadEntry,
  decodeDaBlockView,
  EMPTY_MERKLE_TREE_ROOT,
  encodeDaPayload,
  encodeTransactionRootValue,
  hashBlockHeader,
  type Header,
} from "../src/index.js";

type GoldenTransaction = {
  readonly canonicalTransactionCborHex: string;
  readonly txIdHex: string;
};

const golden = JSON.parse(
  readFileSync(
    new URL(
      "../../mg-sequencer/tests/fixtures/transaction-root-v1.generated.json",
      import.meta.url,
    ),
    "utf8",
  ),
) as { readonly transactions: readonly GoldenTransaction[] };

const transactions = golden.transactions.map((tx) => ({
  id: tx.txIdHex,
  tx: tx.canonicalTransactionCborHex,
}));

const entries = (seed: number, count: number): DaPayloadEntry[] =>
  Array.from({ length: count }, (_, index) => [
    (seed + count - index).toString(16).padStart(2, "0").repeat(32),
    (seed * 7 + index).toString(16).padStart(2, "0").repeat(8),
  ]);

/** A list as today's body type holds it: each entry its own tuple. */
const copied = (list: readonly DaBlockEntry[]): DaPayloadEntry[] =>
  list.map(([key, value]) => [key, value]);

const header = (counts: Partial<Header> = {}): Header => ({
  prevUtxosRoot: "01".repeat(32),
  utxosRoot: "02".repeat(32),
  withdrawalsRoot: EMPTY_MERKLE_TREE_ROOT,
  forcedTransactionsRoot: EMPTY_MERKLE_TREE_ROOT,
  transactionsRoot: EMPTY_MERKLE_TREE_ROOT,
  depositsRoot: EMPTY_MERKLE_TREE_ROOT,
  transitionTraceRoot: EMPTY_MERKLE_TREE_ROOT,
  eventToStepRoot: EMPTY_MERKLE_TREE_ROOT,
  validationTracesRoot: EMPTY_MERKLE_TREE_ROOT,
  withdrawalCount: 0n,
  forcedTransactionCount: 0n,
  l2TransactionCount: 0n,
  depositCount: 0n,
  totalEventCount: 0n,
  transitionStepCount: 0n,
  validationTraceCount: 0n,
  startTime: 1_000n,
  endTime: 1_999n,
  blockSlot: 1n,
  expectedNetworkId: 0n,
  minFeeA: 0n,
  minFeeB: 0n,
  totalFees: 0n,
  prevHeaderHash: "06".repeat(28),
  operatorVkey: "07".repeat(28),
  protocolVersion: 1n,
  ...counts,
});

/** The block the view of `bytes` states, beside the header `block` gave. */
const blockOf = async (
  bytes: Buffer,
  given: Header,
): Promise<{ readonly block: DaBlock; readonly view: DaBlockView }> => {
  const view = await decodeDaBlockView(bytes);
  const forcedTx = new Map(view.forced_transaction_preimages);
  return {
    view,
    block: {
      header: given,
      transactions: view.transaction_preimages.map(([id, tx]) => ({ id, tx })),
      withdrawals: view.withdrawals,
      deposits: view.deposits,
      forcedTransactions: view.forced_transactions.map(([key, value]) => ({
        key,
        value,
        tx: forcedTx.get(key)!,
      })),
      transitionTrace: view.transition_trace,
      eventToStep: view.event_to_step,
    },
  };
};

const everyKind: DaBlock = {
  header: header({
    withdrawalCount: 1n,
    forcedTransactionCount: 2n,
    l2TransactionCount: BigInt(transactions.length),
    depositCount: 3n,
    totalEventCount: 6n + BigInt(transactions.length),
    transitionStepCount: 4n,
  }),
  transactions,
  withdrawals: entries(0x10, 1),
  deposits: entries(0x40, 3),
  forcedTransactions: entries(0x20, 2).map(([key, value], index) => ({
    key,
    value,
    tx: (0x30 + index).toString(16).repeat(40),
  })),
  transitionTrace: entries(0x50, 4),
  eventToStep: entries(0x60, 4),
};

describe("a block's DA bytes", () => {
  it("decode back to the block they were built from, every kind of entry in the order given", async () => {
    const { block, view } = await blockOf(
      await daBlockEnvelope(everyKind),
      everyKind.header,
    );

    expect(block).toStrictEqual(everyKind);
    expect(view.transactions).toStrictEqual(
      transactions.map(({ id, tx }) => [
        id,
        encodeTransactionRootValue(Buffer.from(tx, "hex")).toString("hex"),
      ]),
    );
  });

  it("decode back to an empty block", async () => {
    const empty: DaBlock = { header: header() };
    const { view } = await blockOf(await daBlockEnvelope(empty), empty.header);

    expect(Object.values(view).every((list) => list.length === 0)).toBe(true);
  });

  it("decode back to a block of deposits only", async () => {
    const deposits: DaBlock = {
      header: header({ depositCount: 2n, totalEventCount: 2n }),
      deposits: entries(0x40, 2),
    };
    const { block } = await blockOf(
      await daBlockEnvelope(deposits, { mode: "zstd" }),
      deposits.header,
    );

    expect(block).toStrictEqual({
      header: deposits.header,
      transactions: [],
      withdrawals: [],
      deposits: deposits.deposits,
      forcedTransactions: [],
      transitionTrace: [],
      eventToStep: [],
    });
  });
});

describe("today's payload body the bytes carry", () => {
  const handBuilt = async (
    block: Required<Omit<DaBlock, "forcedTransactions">>,
  ) =>
    encodeDaPayload({
      version: DA_PAYLOAD_VERSION,
      block_body: {
        header_hash: await Effect.runPromise(hashBlockHeader(block.header)),
        header: block.header,
        withdrawals: copied(block.withdrawals),
        forced_transactions: [],
        transactions: block.transactions.map(({ id, tx }) => [
          id,
          encodeTransactionRootValue(Buffer.from(tx, "hex")).toString("hex"),
        ]),
        transaction_preimages: block.transactions.map(({ id, tx }) => [id, tx]),
        forced_transaction_preimages: [],
        deposits: copied(block.deposits),
        transition_trace: copied(block.transitionTrace),
        event_to_step: copied(block.eventToStep),
        validation_traces: copied(block.validationTraces),
        validation_trace_witnesses: [],
        counts: {
          withdrawalCount: block.header.withdrawalCount,
          forcedTransactionCount: block.header.forcedTransactionCount,
          l2TransactionCount: block.header.l2TransactionCount,
          depositCount: block.header.depositCount,
          totalEventCount: block.header.totalEventCount,
          transitionStepCount: block.header.transitionStepCount,
          validationTraceCount: BigInt(block.validationTraces.length),
        },
      },
    });

  it("equals the hand-built body of a block with two transactions and their trace members", async () => {
    const block = {
      header: header({
        l2TransactionCount: 2n,
        totalEventCount: 2n,
        transitionStepCount: 2n,
      }),
      transactions,
      withdrawals: [],
      deposits: [],
      transitionTrace: entries(0x50, 2),
      eventToStep: entries(0x60, 2),
      validationTraces: entries(0x70, 2),
    };
    const bytes = encodeDaBlock(block);

    expect(bytes.equals(await handBuilt(block))).toBe(true);
    expect(createHash("sha256").update(bytes).digest("hex")).toBe(
      "72184ce7e763d4ea2d4404ddbe46713cd03d4eedcc2be006266fc706549ebd9d",
    );
  });

  it("keeps the header's counts where the block's lists disagree with them", async () => {
    const block = {
      header: header({
        depositCount: 1n,
        totalEventCount: 1n,
        transitionStepCount: 1n,
      }),
      transactions: [],
      withdrawals: [],
      deposits: [["01", "02"] as DaPayloadEntry],
      transitionTrace: [],
      eventToStep: [],
      validationTraces: [],
    };

    expect(encodeDaBlock(block).equals(await handBuilt(block))).toBe(true);
  });

  it("is wrapped in the envelope a DA source serves", async () => {
    const inner = encodeDaBlock(everyKind);

    expect(
      (await daBlockEnvelope(everyKind, { mode: "zstd" })).equals(
        await wrapDaPayload(inner, { mode: "zstd", zstdLevel: 3 }),
      ),
    ).toBe(true);
  });
});
