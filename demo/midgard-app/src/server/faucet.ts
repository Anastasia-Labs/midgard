/** Pays test ada on Cardano from the faucet's own wallet, one at a time. */
import {
  type LucidEvolution,
  OgmiosJsonRpcError,
  type TxSigned,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Either } from "effect";

import { type FaucetGrant } from "../shared/api.js";
import { type FaucetLedger } from "./faucet-ledger.js";
import { Refusal } from "./refusal.js";

/**
 * Submits a signed transaction. "refused" is the node's own answer, so nothing
 * was spent. After any other failure, such as a timeout, the transaction may
 * have reached Cardano: that is "unknown".
 */
const sendToCardano = async (
  signed: TxSigned,
): Promise<"accepted" | "refused" | "unknown"> => {
  const sent = await signed.submitSafe();
  if (Either.isRight(sent)) return "accepted";
  const { cause } = sent.left;
  console.error(`could not submit ${signed.toHash()}:`, cause);
  return cause instanceof OgmiosJsonRpcError ? "refused" : "unknown";
};

export type Faucet = {
  readonly pay: (
    address: string,
    clientIp: string | undefined,
  ) => Promise<FaucetGrant>;
};

export const createFaucet = ({
  openWallet,
  ledger,
  dripLovelace,
}: {
  /** A new Lucid instance with the faucet's wallet selected. */
  readonly openWallet: () => Promise<LucidEvolution>;
  readonly ledger: FaucetLedger;
  readonly dripLovelace: bigint;
}): Faucet => {
  /** Coins left by the last payment, which the indexer may not have seen yet. */
  let change: readonly UTxO[] | undefined;

  /** The payment's hash, or undefined when it certainly was not made. */
  const send = async (address: string): Promise<string | undefined> => {
    let signed;
    let remaining: readonly UTxO[];
    try {
      const lucid = await openWallet();
      const [left, , tx] = await lucid
        .newTx()
        .pay.ToAddress(address, { lovelace: dripLovelace })
        .chain({
          localUPLCEval: true,
          ...(change === undefined ? {} : { presetWalletInputs: [...change] }),
        });
      remaining = left;
      signed = await tx.sign.withWallet().complete();
    } catch (cause) {
      console.error("could not build a faucet payment:", cause);
      return undefined;
    }
    const sent = await sendToCardano(signed);
    if (sent === "refused") return undefined;
    if (sent === "unknown") {
      change = undefined;
      throw new Refusal(
        502,
        "The payment was sent, but Cardano has not confirmed receiving it. It may still arrive in a few minutes.",
      );
    }
    change = remaining;
    return signed.toHash();
  };

  const payNow = async (address: string, clientIp: string) => {
    const reservation = await ledger.reserve(address, clientIp);
    let txHash = await send(address);
    // Remembered coins can be out of date, so try once with the wallet's own.
    if (txHash === undefined && change !== undefined) {
      change = undefined;
      txHash = await send(address);
    }
    if (txHash === undefined) {
      await reservation.release();
      throw new Refusal(
        502,
        "The faucet cannot pay right now. Please try again later.",
      );
    }
    return { txHash, lovelace: dripLovelace.toString() };
  };

  let queue: Promise<unknown> = Promise.resolve();
  return {
    pay: (address, clientIp) => {
      if (clientIp === undefined)
        throw new Refusal(503, "The faucet is not set up correctly.");
      const payment = queue.then(() => payNow(address, clientIp));
      queue = payment.catch(() => undefined);
      return payment;
    },
  };
};
