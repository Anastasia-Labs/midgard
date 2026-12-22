/** Which of a Cardano wallet's coins are sent along to build a transaction. */
import { CML } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { largestCoins } from "../src/web/chain/decode.js";

const address = CML.Address.from_hex(`60${"ab".repeat(28)}`);

/** A coin as CIP-30 gives it, its bulk made of tokens. */
const coin = (index: number, lovelace: bigint, tokens: number): string => {
  const assets = CML.MultiAsset.new();
  const policy = CML.ScriptHash.from_hex("cd".repeat(28));
  for (let token = 0; token < tokens; token += 1)
    assets.set(
      policy,
      CML.AssetName.from_raw_bytes(new Uint8Array(32).fill(token)),
      1n,
    );
  return CML.TransactionUnspentOutput.new(
    CML.TransactionInput.new(
      CML.TransactionHash.from_hex("ee".repeat(32)),
      BigInt(index),
    ),
    CML.TransactionOutput.new(address, CML.Value.new(lovelace, assets)),
  ).to_cbor_hex();
};

describe("largestCoins", () => {
  it("stays within one request however full of tokens the coins are", () => {
    const full = Array.from({ length: 20 }, (_, index) =>
      coin(index, 2_000_000n + BigInt(index), 100),
    );
    const plain = coin(20, 1_500_000n, 0);
    const limit = full[0]!.length * 4 + plain.length;
    const chosen = largestCoins([plain, ...full], 100, limit);
    expect(chosen.join("").length).toBeLessThanOrEqual(limit);
    // The most ada first, and a small coin still fits in what is left.
    expect(chosen).toEqual([...full.slice(16).reverse(), plain]);
  });

  it("leaves out the smallest when there are too many", () => {
    const coins = [3n, 9n, 6n].map((ada, index) =>
      coin(index, ada * 1_000_000n, 0),
    );
    expect(largestCoins(coins, 2, Infinity)).toEqual([coins[1], coins[2]]);
  });
});
