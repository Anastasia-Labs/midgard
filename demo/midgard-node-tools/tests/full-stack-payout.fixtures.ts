import { CML, walletFromSeed } from "@lucid-evolution/lucid";
import { entropyToMnemonic } from "bip39";

import type {
  OrderTokenOutput,
  PayoutConclusion,
} from "../src/full-stack/payout-body.js";

export const recipient = walletFromSeed(entropyToMnemonic("11".repeat(16)), {
  network: "Preprod",
}).address;
export const stranger = walletFromSeed(entropyToMnemonic("22".repeat(16)), {
  network: "Preprod",
}).address;
export const PAYOUT = 10_000_000n;
export const payoutAssets = { lovelace: String(PAYOUT) };

/** A Cardano transaction body with these outputs, as L1 carries it. */
export function payoutBody(
  outputs: readonly { address: string; lovelace: bigint }[],
): PayoutConclusion {
  const list = CML.TransactionOutputList.new();
  for (const { address, lovelace } of outputs)
    list.add(
      CML.TransactionOutput.new(
        CML.Address.from_bech32(address),
        CML.Value.from_coin(lovelace),
      ),
    );
  const body = CML.TransactionBody.new(
    CML.TransactionInputList.new(),
    list,
    1n,
  );
  return {
    txHash: CML.hash_transaction(body).to_hex(),
    bodyCbor: body.to_cbor_hex(),
  };
}
/** The exact payout to the recipient, with change to another address. */
export const exactPayout = payoutBody([
  { address: recipient, lovelace: PAYOUT },
  { address: stranger, lovelace: 3_000_000n },
]);

export const ORDER_TX = "65".repeat(32);
export const MOVE_TX = "1f".repeat(32);
/**
 * The order token's outputs as a follower holds them: the admitted order
 * output, moved by a predecessor update, and the current order output spent
 * by `conclusion` (direct 1-tx settlement or absorption), or unspent while
 * unretired.
 */
export const orderToken = (
  conclusion: PayoutConclusion | null,
): OrderTokenOutput[] => [
  { txHash: ORDER_TX, spentTx: MOVE_TX, spenderBody: "a0" },
  {
    txHash: MOVE_TX,
    spentTx: conclusion?.txHash ?? null,
    spenderBody: conclusion?.bodyCbor ?? null,
  },
];
