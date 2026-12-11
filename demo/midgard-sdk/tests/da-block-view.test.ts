import { createHash } from "node:crypto";
import { readFileSync } from "node:fs";

import {
  daBlockEnvelope,
  encodeDaBlock,
} from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { describe, expect, it } from "vitest";

import {
  daBlockPayloadSha256,
  type DaBlockView,
  type DaPayloadEntry,
  decodeDaBlockView,
  EMPTY_MERKLE_TREE_ROOT,
  encodeTransactionRootValue,
} from "../src/index.js";

type GoldenTransaction = {
  readonly keyHex: string;
  readonly valueCborHex: string;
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

const byKey = (entries: DaPayloadEntry[]): DaPayloadEntry[] =>
  entries.sort(([left], [right]) => (left < right ? -1 : left > right ? 1 : 0));

const filler = (seed: number, count: number): DaPayloadEntry[] =>
  byKey(
    Array.from({ length: count }, (_, index) => [
      (seed + index).toString(16).padStart(2, "0").repeat(32),
      (seed * 7 + index).toString(16).padStart(2, "0").repeat(8),
    ]),
  );

const goldenBlock = () => {
  const transactions = golden.transactions
    .map((tx) => ({ id: tx.txIdHex, tx: tx.canonicalTransactionCborHex }))
    .sort((left, right) =>
      left.id < right.id ? -1 : left.id > right.id ? 1 : 0,
    );
  const counts = {
    withdrawalCount: 1n,
    forcedTransactionCount: 2n,
    l2TransactionCount: BigInt(transactions.length),
    depositCount: 3n,
    totalEventCount: 6n + BigInt(transactions.length),
    transitionStepCount: 4n,
    validationTraceCount: 0n,
  };
  const forcedPreimages = filler(0x30, 2);
  return {
    header: {
      prevUtxosRoot: "01".repeat(32),
      utxosRoot: "02".repeat(32),
      withdrawalsRoot: EMPTY_MERKLE_TREE_ROOT,
      forcedTransactionsRoot: EMPTY_MERKLE_TREE_ROOT,
      transactionsRoot: "03".repeat(32),
      depositsRoot: EMPTY_MERKLE_TREE_ROOT,
      transitionTraceRoot: "04".repeat(32),
      eventToStepRoot: "05".repeat(32),
      validationTracesRoot: EMPTY_MERKLE_TREE_ROOT,
      ...counts,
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
    },
    withdrawals: filler(0x10, 1),
    forcedTransactions: filler(0x20, 2).map(([key, value], index) => ({
      key,
      value,
      tx: forcedPreimages[index]![1],
    })),
    transactions,
    deposits: filler(0x40, 3),
    transitionTrace: filler(0x50, 4),
    eventToStep: filler(0x60, 4),
  };
};

const envelope = (block: ReturnType<typeof goldenBlock>): Promise<Buffer> =>
  daBlockEnvelope(block);

describe("decodeDaBlockView", () => {
  it("returns the block's eight lists in the order the bytes carry them, and nothing else", async () => {
    const block = goldenBlock();
    const view = await decodeDaBlockView(await envelope(block));

    expect(view).toStrictEqual({
      withdrawals: block.withdrawals,
      forced_transactions: block.forcedTransactions.map(({ key, value }) => [
        key,
        value,
      ]),
      transactions: byKey(
        golden.transactions.map((tx) => [tx.keyHex, tx.valueCborHex]),
      ),
      transaction_preimages: block.transactions.map(({ id, tx }) => [id, tx]),
      forced_transaction_preimages: block.forcedTransactions.map(
        ({ key, tx }) => [key, tx],
      ),
      deposits: block.deposits,
      transition_trace: block.transitionTrace,
      event_to_step: block.eventToStep,
    });
  });

  it("carries transaction leaves equal to the ones each transaction's full bytes derive", async () => {
    const view = await decodeDaBlockView(await envelope(goldenBlock()));
    const preimages = new Map(view.transaction_preimages);

    expect(view.transactions).toStrictEqual(
      byKey(golden.transactions.map((tx) => [tx.keyHex, tx.valueCborHex])),
    );
    expect(view.transactions).toHaveLength(golden.transactions.length);
    for (const [txId, leaf] of view.transactions) {
      const preimage = preimages.get(txId);
      expect(preimage).toBeDefined();
      expect(
        encodeTransactionRootValue(Buffer.from(preimage!, "hex")).toString(
          "hex",
        ),
      ).toBe(leaf);
    }
  });

  it("exposes none of the five members the bytes will stop carrying", () => {
    const readDropped = (view: DaBlockView): readonly unknown[] => [
      // @ts-expect-error the header is read from L1, never from the bytes.
      view.header,
      // @ts-expect-error the header hash is read from L1, never from the bytes.
      view.header_hash,
      // @ts-expect-error a reader counts the view's lists itself.
      view.counts,
      // @ts-expect-error no root commits validation traces.
      view.validation_traces,
      // @ts-expect-error no root commits validation trace witnesses.
      view.validation_trace_witnesses,
    ];
    expect(readDropped).toBeTypeOf("function");
  });

  it("decodes one buffer once and does not keep a failed decode", async () => {
    const bytes = await envelope(goldenBlock());
    expect(await decodeDaBlockView(bytes)).toBe(await decodeDaBlockView(bytes));

    const reused = Buffer.alloc(bytes.length);
    await expect(decodeDaBlockView(reused)).rejects.toThrow();
    await expect(daBlockPayloadSha256(reused)).rejects.toThrow();
    bytes.copy(reused);
    expect(await decodeDaBlockView(reused)).toStrictEqual(
      await decodeDaBlockView(bytes),
    );
  });

  it("names a copy by the SHA-256 of its payload inside the envelope", async () => {
    const block = goldenBlock();
    const inner = encodeDaBlock(block);
    const compressed = await daBlockEnvelope(block, { mode: "zstd" });

    expect(await daBlockPayloadSha256(compressed)).toBe(
      createHash("sha256").update(inner).digest("hex"),
    );
  });
});
