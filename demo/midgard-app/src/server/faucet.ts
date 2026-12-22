/** Pays test ada on Cardano from the faucet's own wallet, one at a time. */
import {
  getAddressDetails,
  type LucidEvolution,
  OgmiosJsonRpcError,
  type UTxO,
} from "@lucid-evolution/lucid";

import { type FaucetGrant } from "../shared/api.js";
import { type FaucetLedger } from "./faucet-ledger.js";
import { Refusal } from "./refusal.js";

export type Faucet = {
  readonly pay: (
    address: string,
    clientIp: string | undefined,
  ) => Promise<FaucetGrant>;
};

const requirePayableAddress = (address: string): void => {
  let payable: boolean;
  try {
    const { networkId, paymentCredential } = getAddressDetails(address);
    payable = networkId === 0 && paymentCredential?.type === "Key";
  } catch {
    payable = false;
  }
  if (!payable)
    throw new Refusal(400, "That is not a test network wallet address.");
};

export const createFaucet = ({
  openWallet,
  ledger,
  dripLovelace,
}: {
  /** A Lucid instance with the faucet's wallet selected. */
  readonly openWallet: () => Promise<LucidEvolution>;
  readonly ledger: FaucetLedger;
  readonly dripLovelace: bigint;
}): Faucet => {
  /** Coins left by the last payment, which the indexer may not have seen yet. */
  let change: readonly UTxO[] | undefined;

  const send = async (
    address: string,
    submission: { started: boolean },
  ): Promise<string> => {
    const lucid = await openWallet();
    try {
      if (change !== undefined) lucid.overrideUTxOs([...change]);
      const [remaining, , tx] = await lucid
        .newTx()
        .pay.ToAddress(address, { lovelace: dripLovelace })
        .chain({ localUPLCEval: true });
      const signed = await tx.sign.withWallet().complete();
      submission.started = true;
      const txHash = await signed.submit();
      change = remaining;
      return txHash;
    } finally {
      lucid.clearUTxOOverride();
    }
  };

  const payNow = async (address: string, clientIp: string) => {
    const reservation = await ledger.reserve(address, clientIp);
    for (;;) {
      const submission = { started: false };
      const remembered = change !== undefined;
      try {
        const txHash = await send(address, submission);
        return { txHash, lovelace: dripLovelace.toString() };
      } catch (cause) {
        change = undefined;
        const unpaid =
          !submission.started || cause instanceof OgmiosJsonRpcError;
        // Remembered coins can be out of date, so try once with the wallet's own.
        if (unpaid && remembered) continue;
        if (unpaid) await reservation.release();
        console.error("faucet payment failed:", cause);
        throw new Refusal(
          502,
          unpaid
            ? "The faucet cannot pay right now. Please try again later."
            : "The payment was sent, but Cardano has not confirmed receiving it. It may still arrive in a few minutes.",
        );
      }
    }
  };

  let queue: Promise<unknown> = Promise.resolve();
  return {
    pay: (address, clientIp) => {
      requirePayableAddress(address);
      if (clientIp === undefined)
        throw new Refusal(503, "The faucet is not set up correctly.");
      const payment = queue.then(() => payNow(address, clientIp));
      queue = payment.catch(() => undefined);
      return payment;
    },
  };
};
