import { createHash } from "node:crypto";
import { readFileSync } from "node:fs";

import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import { describe, expect, it } from "vitest";

import {
  DA_PAYLOAD_VERSION,
  daBlockPayloadSha256,
  type DaBlockView,
  type DaPayload,
  type DaPayloadEntry,
  decodeDaBlockView,
  EMPTY_MERKLE_TREE_ROOT,
  encodeDaPayload,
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

const goldenBlock = (): DaPayload["block_body"] => {
  const transactions = byKey(
    golden.transactions.map((tx) => [tx.keyHex, tx.valueCborHex]),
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
  return {
    header_hash: "0a".repeat(28),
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
    forced_transactions: filler(0x20, 2),
    transactions,
    transaction_preimages: byKey(
      golden.transactions.map((tx) => [
        tx.txIdHex,
        tx.canonicalTransactionCborHex,
      ]),
    ),
    forced_transaction_preimages: filler(0x30, 2),
    deposits: filler(0x40, 3),
    transition_trace: filler(0x50, 4),
    event_to_step: filler(0x60, 4),
    validation_traces: [],
    validation_trace_witnesses: [],
    counts,
  };
};

const envelope = (body: DaPayload["block_body"]): Promise<Buffer> =>
  wrapDaPayload(
    encodeDaPayload({ version: DA_PAYLOAD_VERSION, block_body: body }),
    { mode: "identity" },
  );

describe("decodeDaBlockView", () => {
  it("returns the block's eight lists in the order the bytes carry them, and nothing else", async () => {
    const body = goldenBlock();
    const view = await decodeDaBlockView(await envelope(body));

    expect(view).toStrictEqual({
      withdrawals: body.withdrawals,
      forced_transactions: body.forced_transactions,
      transactions: body.transactions,
      transaction_preimages: body.transaction_preimages,
      forced_transaction_preimages: body.forced_transaction_preimages,
      deposits: body.deposits,
      transition_trace: body.transition_trace,
      event_to_step: body.event_to_step,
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
    const body = goldenBlock();
    const inner = encodeDaPayload({
      version: DA_PAYLOAD_VERSION,
      block_body: body,
    });
    const compressed = await wrapDaPayload(inner, { mode: "zstd" });

    expect(await daBlockPayloadSha256(compressed)).toBe(
      createHash("sha256").update(inner).digest("hex"),
    );
  });
});
