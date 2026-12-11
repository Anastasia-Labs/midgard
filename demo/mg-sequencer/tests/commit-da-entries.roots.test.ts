/**
 * The DA client's content of a block rebuilds the six roots its header
 * commits, the way a committee member rebuilds them: the entries are cut
 * into blobs and read back, each transaction's leaf is derived from its
 * bytes alone, and every other entry's key and value are its leaf. The roots
 * must equal the ones the old payload's sections build for the same block,
 * and the transaction and forced roots the golden fixture pins.
 */
import { readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";

import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
} from "@al-ft/midgard-core/codec";
import {
  DaBlobCutter,
  type DaCutList,
  type DaEntry,
  decodeDaBlob,
  encodeDaBlob,
  encodeDaEntry,
} from "@al-ft/midgard-core/da-blob";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  DepositsDB,
  ForcedTransactionsDB,
  WithdrawalsDB,
} from "../src/database/index.js";
import { Columns as TxColumns } from "../src/database/utils/tx.js";
import { assembleDaPayload } from "../src/workers/commit-block-header/da-payload.build-da-payload-insert.js";
import {
  computeDaPayloadRoots,
  headerCounts,
} from "../src/workers/commit-block-header/da-payload.compute-da-payload-roots.js";
import {
  commitDaPayloadSections,
  type DaPayloadBlockContent,
} from "../src/workers/commit-block-header/submission.assert-pre-submit-da-payload-size.js";
import { buildAuthenticatedRootFromEncodedEntries } from "../src/workers/commit-block-header/transition-roots.js";
import { commitDaEntries } from "../src/workers/utils/commit-da-entries.js";
import { blockContentFor, header } from "./helpers/commit-da-frame-fixtures.js";

type Golden = {
  readonly transactions: readonly {
    readonly txIdHex: string;
    readonly canonicalTransactionCborHex: string;
  }[];
  readonly forcedOrders: readonly {
    readonly keyHex: string;
    readonly valueCborHex: string;
    readonly canonicalTransactionCborHex: string;
  }[];
  readonly roots: {
    readonly transactions: { readonly rootHex: string };
    readonly forcedTransactions: { readonly rootHex: string };
  };
};

const golden = JSON.parse(
  readFileSync(
    fileURLToPath(
      new URL("./fixtures/transaction-root-v1.generated.json", import.meta.url),
    ),
    "utf8",
  ),
) as Golden;

const bytes = (hexText: string) => Buffer.from(hexText, "hex");

const outputReference = (txByte: string, outputIndex: bigint) =>
  bytes(
    Data.to(
      { transactionId: txByte.repeat(32), outputIndex },
      SDK.OutputReference,
    ),
  );

/** A block of every kind, each kind out of key order. */
const content = (): DaPayloadBlockContent => {
  const txs = golden.transactions.map((tx, at) => ({
    [TxColumns.TX_ID]: bytes(tx.txIdHex),
    [TxColumns.TX]: bytes(tx.canonicalTransactionCborHex),
    [TxColumns.TIMESTAMPTZ]: new Date(1_780_000_000_000 + at),
  }));
  const withdrawal = (id: Buffer, info: string) =>
    ({
      [WithdrawalsDB.Columns.ID]: id,
      [WithdrawalsDB.Columns.SETTLEMENT_EVENT_INFO]: bytes(info),
    }) as unknown as WithdrawalsDB.Entry;
  const deposit = (id: Buffer, info: string) =>
    ({
      [DepositsDB.Columns.ID]: id,
      [DepositsDB.Columns.INFO]: bytes(info),
    }) as unknown as DepositsDB.Entry;
  return {
    ...blockContentFor(txs),
    includedWithdrawalEntries: [
      withdrawal(outputReference("b2", 1n), "d87980"),
      withdrawal(outputReference("a1", 0n), "d87a80"),
    ],
    includedDepositEntries: [
      deposit(outputReference("d9", 2n), "4103"),
      deposit(outputReference("c4", 0n), "4104"),
    ],
    includedForcedTransactionEntries: [...golden.forcedOrders].reverse().map(
      (order) =>
        ({
          [ForcedTransactionsDB.Columns.TX_ORDER_ID]: bytes(order.keyHex),
          [ForcedTransactionsDB.Columns.FORCED_INCLUSION_VALUE]: bytes(
            order.valueCborHex,
          ),
          [ForcedTransactionsDB.Columns.NATIVE_TX_CBOR]: bytes(
            order.canonicalTransactionCborHex,
          ),
        }) as unknown as ForcedTransactionsDB.Entry,
    ),
  };
};

const run = <A, E>(effect: Effect.Effect<A, E>) => Effect.runPromise(effect);

/** The entries a member reads: cut into blobs, encoded and decoded back. */
const throughBlobs = async (entries: readonly DaEntry[]) => {
  const cutter = new DaBlobCutter();
  const lists: DaCutList[] = [];
  for (const entry of entries) {
    const closed = cutter.append(encodeDaEntry(entry));
    if (closed !== undefined) lists.push(closed);
  }
  const last = cutter.close();
  if (last !== undefined) lists.push(last);
  const read = await Promise.all(
    lists.map(async (list) => decodeDaBlob(await encodeDaBlob(list.inner))),
  );
  return read.flat();
};

type Leaf = { readonly key: Buffer; readonly value: Buffer };

/** Each root's leaves, as a member derives them from the entries. */
const leavesOf = (entries: readonly DaEntry[]) => {
  const leaves = {
    transactions: [] as Leaf[],
    withdrawals: [] as Leaf[],
    deposits: [] as Leaf[],
    forced: [] as Leaf[],
    transitionTrace: [] as Leaf[],
    eventToStep: [] as Leaf[],
  };
  const leaf = (key: Uint8Array, value: Uint8Array): Leaf => ({
    key: Buffer.from(key),
    value: Buffer.from(value),
  });
  for (const entry of entries) {
    if (entry.kind === "transaction") {
      const tx = decodeMidgardNativeTxFullFromCanonicalCbor(entry.tx);
      leaves.transactions.push(
        leaf(
          computeMidgardNativeTxId(tx),
          SDK.encodeValidatedTransactionRootValue(tx),
        ),
      );
    } else {
      const into = {
        withdrawal: leaves.withdrawals,
        deposit: leaves.deposits,
        forcedTransaction: leaves.forced,
        transitionStep: leaves.transitionTrace,
        eventToStep: leaves.eventToStep,
      }[entry.kind];
      into.push(leaf(entry.key, entry.value));
    }
  }
  return leaves;
};

const rootOf = (domain: SDK.RootDomain, leaves: readonly Leaf[]) =>
  run(buildAuthenticatedRootFromEncodedEntries(domain, [...leaves])).then(
    (built) => built.root,
  );

describe("a block's DA client content", () => {
  it("rebuilds the six roots its header commits, as a member does", async () => {
    const block = content();
    const sections = await run(commitDaPayloadSections(block));
    const expected = await run(
      computeDaPayloadRoots(
        assembleDaPayload({
          headerHash: "33".repeat(28),
          header,
          counts: headerCounts(header),
          sections,
        }).block_body,
        header.utxosRoot,
      ),
    );
    expect(expected.transactionsRoot).toBe(golden.roots.transactions.rootHex);
    expect(expected.forcedTransactionsRoot).toBe(
      golden.roots.forcedTransactions.rootHex,
    );

    const built = await run(commitDaEntries(block));
    const leaves = leavesOf(
      await throughBlobs([
        ...built.transactions.map(
          (tx): DaEntry => ({ kind: "transaction", tx: tx.bytes }),
        ),
        ...built.entries,
      ]),
    );
    const domains = SDK.ROOT_DOMAINS;
    expect({
      transactionsRoot: await rootOf(
        domains.transactionsV1,
        leaves.transactions,
      ),
      withdrawalsRoot: await rootOf(domains.withdrawals, leaves.withdrawals),
      depositsRoot: await rootOf(domains.deposits, leaves.deposits),
      forcedTransactionsRoot: await rootOf(
        domains.forcedTransactionsV1,
        leaves.forced,
      ),
      transitionTraceRoot: await rootOf(
        domains.transitionTrace,
        leaves.transitionTrace,
      ),
      eventToStepRoot: await rootOf(domains.eventToStep, leaves.eventToStep),
    }).toEqual({
      transactionsRoot: expected.transactionsRoot,
      withdrawalsRoot: expected.withdrawalsRoot,
      depositsRoot: expected.depositsRoot,
      forcedTransactionsRoot: expected.forcedTransactionsRoot,
      transitionTraceRoot: expected.transitionTraceRoot,
      eventToStepRoot: expected.eventToStepRoot,
    });
    // Every root holds leaves, so an empty tree cannot pass for any of them.
    for (const kind of Object.values(leaves))
      expect(kind.length).toBeGreaterThan(0);
  });
});
