import { createHash } from "node:crypto";
import { readFileSync } from "node:fs";

import {
  decodeMidgardNativeTxWithProofSource,
  decodeSingleCbor,
  deriveMidgardNativeTxFaultEvidenceMaterial,
  deriveMidgardNativeTxProofSource,
  encodeCbor,
} from "@al-ft/midgard-core/codec";
import { encodeDaBlockBytes } from "@al-ft/midgard-core/da-blob";
import { describe, expect, it } from "vitest";

import {
  daBlockPayloadSha256,
  type DaPayloadEntry,
  decodeCanonicalTransactionLeaf,
  decodeDaBlockView,
  encodeTransactionRootValue,
  encodeValidatedTransactionRootValue,
  transactionLeafForEvidence,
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

const blockBytes = () =>
  encodeDaBlockBytes(
    golden.transactions.map(({ canonicalTransactionCborHex }) => ({
      kind: "transaction" as const,
      tx: Buffer.from(canonicalTransactionCborHex, "hex"),
    })),
  );

describe("decodeDaBlockView", () => {
  it("returns only the eight reader lists and orders leaves and preimages by id", async () => {
    expect(await decodeDaBlockView(await blockBytes())).toStrictEqual({
      withdrawals: [],
      forced_transactions: [],
      transactions: byKey(
        golden.transactions.map((tx) => [tx.keyHex, tx.valueCborHex]),
      ),
      transaction_preimages: byKey(
        golden.transactions.map((tx) => [
          tx.txIdHex,
          tx.canonicalTransactionCborHex,
        ]),
      ),
      forced_transaction_preimages: [],
      deposits: [],
      transition_trace: [],
      event_to_step: [],
    });
  });

  it("derives the same proof bytes for strict, predecoded and evidence leaves", () => {
    expect(golden.transactions.length).toBeGreaterThan(0);
    for (const vector of golden.transactions) {
      const bytes = Buffer.from(vector.canonicalTransactionCborHex, "hex");
      const { key, value, tx } = decodeCanonicalTransactionLeaf(bytes);
      expect(key.toString("hex")).toBe(vector.keyHex);
      expect(value.toString("hex")).toBe(vector.valueCborHex);
      expect(encodeTransactionRootValue(bytes)).toEqual(value);
      expect(encodeValidatedTransactionRootValue(tx)).toEqual(value);
      expect(transactionLeafForEvidence(bytes)).toEqual([
        vector.keyHex,
        vector.valueCborHex,
      ]);
      expect(decodeMidgardNativeTxWithProofSource(bytes)).toEqual({
        tx,
        proofSource: deriveMidgardNativeTxProofSource(tx),
      });
    }
  });

  it("refuses a supplied compact with a different witness commitment", () => {
    const { tx } = decodeCanonicalTransactionLeaf(
      Buffer.from(golden.transactions[0]!.canonicalTransactionCborHex, "hex"),
    );
    const changed = Buffer.from(tx.compact.transactionWitnessSetHash);
    changed[0] = changed[0]! ^ 1;
    expect(() =>
      encodeValidatedTransactionRootValue({
        ...tx,
        compact: { ...tx.compact, transactionWitnessSetHash: changed },
      }),
    ).toThrow(/transaction_compact\.transaction_witness_set_hash/u);
  });

  it("keeps defective fields available as evidence without admitting them", () => {
    const outer = decodeSingleCbor(
      Buffer.from(golden.transactions[0]!.canonicalTransactionCborHex, "hex"),
    ) as unknown[];
    const body = outer[1] as unknown[];
    body[2] = Buffer.from([0]);
    const malformed = encodeCbor(outer);
    expect(() => decodeCanonicalTransactionLeaf(malformed)).toThrow(
      /outputs is not a canonical/u,
    );
    const evidence = deriveMidgardNativeTxFaultEvidenceMaterial(malformed);
    expect(transactionLeafForEvidence(malformed)[0]).toBe(
      evidence.transactionId.toString("hex"),
    );
    expect(() =>
      transactionLeafForEvidence(malformed.subarray(0, -1)),
    ).toThrow();
  });

  it("decodes one buffer once and does not keep a failed decode", async () => {
    const bytes = await blockBytes();
    expect(await decodeDaBlockView(bytes)).toBe(await decodeDaBlockView(bytes));

    const reused = Buffer.alloc(bytes.length);
    await expect(decodeDaBlockView(reused)).rejects.toThrow();
    await expect(daBlockPayloadSha256(reused)).rejects.toThrow();
    bytes.copy(reused);
    expect(await decodeDaBlockView(reused)).toStrictEqual(
      await decodeDaBlockView(bytes),
    );
  });

  it("binds a cached view and digest to the bytes at the start of each read", async () => {
    const bytes = await blockBytes();
    const original = Buffer.from(bytes);
    const pendingView = decodeDaBlockView(bytes);
    const pendingHash = daBlockPayloadSha256(bytes);
    bytes.fill(0);
    const view = await pendingView;
    expect(view).toStrictEqual(await decodeDaBlockView(original));
    expect(await pendingHash).toBe(
      createHash("sha256").update(original).digest("hex"),
    );
    await expect(decodeDaBlockView(bytes)).rejects.toThrow();
    await expect(daBlockPayloadSha256(bytes)).rejects.toThrow();

    const entry = view.transactions[0]!;
    expect(() => {
      entry[1] = "";
    }).toThrow();
    expect(() => Object.assign(view.transactions, { 0: ["", ""] })).toThrow();
    expect(() => Object.assign(view, { transactions: [] })).toThrow();
  });

  it("names a copy by the SHA-256 of the actual block bytes", async () => {
    const compressed = await blockBytes();

    expect(await daBlockPayloadSha256(compressed)).toBe(
      createHash("sha256").update(compressed).digest("hex"),
    );
  });
});
