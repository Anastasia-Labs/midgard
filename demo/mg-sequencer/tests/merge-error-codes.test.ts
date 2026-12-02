import fs from "node:fs";
import path from "node:path";

import {
  cardanoTxBytesToMidgardNativeTxCanonicalCbor,
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
} from "@al-ft/midgard-core/codec";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { preflightDecodeBlockTxs } from "../src/transactions/state-queue/merge-to-confirmed-state.fetch-canonical-merge-candidate-readiness.js";
import { diagnoseMissingBlockTxs } from "../src/transactions/state-queue/merge-to-confirmed-state.merge-options.js";

type TxFixture = {
  readonly cborHex: string;
};

const txFixture = JSON.parse(
  fs.readFileSync(path.resolve(__dirname, "./txs/txs_0.json"), "utf8"),
)[0] as TxFixture;

describe("diagnoseMissingBlockTxs", () => {
  it("accepts blocks with no indexed native tx payloads", () => {
    expect(diagnoseMissingBlockTxs(0, 0)).toBeUndefined();
  });

  it("flags partial DA payload preimage resolution", () => {
    expect(diagnoseMissingBlockTxs(10, 7)).toEqual({
      reason: "DA_PAYLOAD_TX_PREIMAGES_INCOMPLETE",
      txHashesFound: 10,
      txsResolved: 7,
    });
  });

  it("accepts complete tx linkage", () => {
    expect(diagnoseMissingBlockTxs(5, 5)).toBeUndefined();
  });
});

describe("preflightDecodeBlockTxs", () => {
  /**
   * Converts a transaction fixture into a native transaction accepted by the merge tests.
   */
  const toValidNativeTx = () => {
    const nativeTxCbor = cardanoTxBytesToMidgardNativeTxCanonicalCbor(
      Buffer.from(txFixture.cborHex, "hex"),
    );
    const txId = computeMidgardNativeTxId(
      decodeMidgardNativeTxFullFromCanonicalCbor(nativeTxCbor),
    );
    return { txId, txCbor: nativeTxCbor };
  };

  it("fails when a block tx payload is malformed", () => {
    const malformed = {
      txId: Buffer.alloc(32, 7),
      txCbor: Buffer.alloc(64, 1),
    };
    const result = Effect.runSync(
      Effect.either(preflightDecodeBlockTxs([malformed])),
    );
    const txIdHex = malformed.txId.toString("hex");
    expect(result).toHaveProperty("_tag", "Left");
    expect(result).toHaveProperty("left.reason", "DECODE_FAILED");
    expect(result).toHaveProperty("left.txIdHex", txIdHex);
  });

  it("fails when payload tx_id does not match BlocksDB tx_id", () => {
    const valid = toValidNativeTx();
    const mismatchedTxId = Buffer.from(valid.txId);
    mismatchedTxId[0] ^= 0xff;
    const result = Effect.runSync(
      Effect.either(
        preflightDecodeBlockTxs([
          {
            txId: mismatchedTxId,
            txCbor: valid.txCbor,
          },
        ]),
      ),
    );
    const txIdHex = mismatchedTxId.toString("hex");
    const decodedTxIdHex = valid.txId.toString("hex");
    expect(result).toHaveProperty("_tag", "Left");
    expect(result).toHaveProperty("left.reason", "TX_ID_MISMATCH");
    expect(result).toHaveProperty("left.txIdHex", txIdHex);
    expect(result).toHaveProperty("left.decodedTxIdHex", decodedTxIdHex);
  });

  it("accepts decodable tx payloads with matching tx_id", () => {
    const valid = toValidNativeTx();
    const result = Effect.runSync(
      preflightDecodeBlockTxs([{ txId: valid.txId, txCbor: valid.txCbor }]),
    );
    expect(result).toHaveLength(1);
    expect(result[0].txId.equals(valid.txId)).toBe(true);
  });
});
