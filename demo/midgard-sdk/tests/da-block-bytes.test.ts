import { readFileSync } from "node:fs";

import { splitDaBlockBytes } from "@al-ft/midgard-core/da-blob";
import {
  type DaBlock,
  daBlockEnvelope,
} from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { describe, expect, it } from "vitest";

import {
  type DaBlockView,
  type DaPayloadEntry,
  decodeDaBlockView,
  EMPTY_MERKLE_TREE_ROOT,
  encodeTransactionRootValue,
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

const transactions = golden.transactions
  .map((tx) => ({
    id: tx.txIdHex,
    tx: tx.canonicalTransactionCborHex,
  }))
  .sort((a, b) => (a.id < b.id ? -1 : a.id > b.id ? 1 : 0));

const entries = (seed: number, count: number): DaPayloadEntry[] =>
  Array.from({ length: count }, (_, index) => [
    (seed + index).toString(16).padStart(2, "0").repeat(32),
    (seed * 7 + index).toString(16).padStart(2, "0").repeat(8),
  ]);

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
  it("decode back to the block they were built from, every kind of entry in key order", async () => {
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

  it("orders entries across blobs and leaves duplicate keys visible to root verification", async () => {
    const first = "01".repeat(550_000);
    const second = "02".repeat(550_000);
    const bytes = await daBlockEnvelope({
      header: header(),
      deposits: [
        ["ab", first],
        ["01", second],
        ["ab", "80"],
      ],
    });
    expect(splitDaBlockBytes(bytes)).toHaveLength(2);
    expect((await decodeDaBlockView(bytes)).deposits).toEqual([
      ["01", second],
      ["ab", first],
      ["ab", "80"],
    ]);
  });

  it("does not take an id or counts from the block builder", async () => {
    const tx = transactions[0]!;
    const bytes = await daBlockEnvelope({
      header: header(),
      transactions: [{ ...tx, id: "ff".repeat(32) }],
    });
    expect((await decodeDaBlockView(bytes)).transaction_preimages).toEqual([
      [tx.id, tx.tx],
    ]);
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
