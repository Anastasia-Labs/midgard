/** Sending ada on Midgard, and preparing a coin to move back to Cardano. */
import {
  type CompleteTx,
  InsufficientFundsError,
  LucidMidgard,
  type MidgardProvider,
  type MidgardUtxo,
  ProviderError,
} from "@al-ft/lucid-midgard";

import { type Coin, coinId } from "../node-api.js";
import { UserError } from "../user-error.js";
import { type Account } from "./account.js";

/** Midgard refuses an output below about 0.97 ada; a round floor is kinder. */
export const MIN_OUTPUT_LOVELACE = 1_000_000n;

export type Payment = {
  readonly to: string;
  readonly lovelace: bigint;
  /** Send every coin: the recipient gets the balance less the fee. */
  readonly everything: boolean;
  /** Coins on their way back to Cardano, as `txHash#index`: not to be spent. */
  readonly reserved: ReadonlySet<string>;
};

export type PreparedPayment = {
  readonly txHash: string;
  readonly lovelace: bigint;
  readonly fee: bigint;
  /** "unknown" when the node never answered: it may still have taken it. */
  readonly submit: () => Promise<"accepted" | "unknown">;
};

const plainLovelace = (utxo: MidgardUtxo): bigint =>
  utxo.output.assets.lovelace ?? 0n;

const isPlain = (utxo: MidgardUtxo): boolean =>
  Object.entries(utxo.output.assets).every(
    ([unit, amount]) => unit === "lovelace" || amount === 0n,
  );

const userFacing = (cause: unknown): unknown => {
  if (cause instanceof InsufficientFundsError)
    return new UserError(
      "You do not have enough ADA for that amount plus the network fee.",
    );
  if (cause instanceof ProviderError)
    return new UserError(
      cause.retryable
        ? "Midgard could not be reached. Please try again in a moment."
        : "Midgard did not accept this transaction. Your funds have not moved.",
    );
  return cause;
};

const orUserError = async <T>(work: () => Promise<T>): Promise<T> => {
  try {
    return await work();
  } catch (cause) {
    throw userFacing(cause);
  }
};

const openMidgard = async (provider: MidgardProvider, account: Account) => {
  const midgard = await LucidMidgard.new(provider, { networkId: 0 });
  midgard.selectWallet.fromPrivateKey(account.privateKey, account.address);
  return midgard;
};

const buildPayment = async (
  midgard: LucidMidgard,
  account: Account,
  { to, lovelace, everything, reserved }: Payment,
): Promise<{ readonly tx: CompleteTx; readonly lovelace: bigint }> => {
  const coins = (await midgard.utxosAt(account.address)).filter(
    ({ txHash, outputIndex }) => !reserved.has(coinId({ txHash, outputIndex })),
  );
  if (coins.length === 0)
    throw new UserError("There is nothing in your Midgard account yet.");
  if (everything) {
    // With no output of its own, the whole balance is change: to the recipient.
    const tx = await midgard
      .newTx()
      .collectFrom(coins)
      .complete({ changeAddress: to });
    return { tx, lovelace: tx.metadata.changeAssets?.lovelace ?? 0n };
  }
  const attempt = (spend: "enough coins" | "every coin") =>
    midgard
      .newTx()
      .collectFrom(spend === "every coin" ? coins : [])
      .pay.ToAddress(to, { lovelace })
      .complete({
        presetWalletInputs: spend === "every coin" ? [] : coins,
      });
  const leavesDust = (tx: CompleteTx) => {
    const left = tx.metadata.changeAssets?.lovelace ?? 0n;
    return left > 0n && left < MIN_OUTPUT_LOVELACE;
  };
  let tx = await attempt("enough coins");
  // The largest coins alone can leave change too small to keep.
  if (leavesDust(tx)) tx = await attempt("every coin");
  if (leavesDust(tx))
    throw new UserError(
      "That would leave less than 1 ADA, which Midgard cannot keep. Send a little less, or send everything.",
    );
  return { tx, lovelace };
};

export const preparePayment = (
  provider: MidgardProvider,
  account: Account,
  payment: Payment,
): Promise<PreparedPayment> =>
  orUserError(async () => {
    const midgard = await openMidgard(provider, account);
    const { tx, lovelace } = await buildPayment(midgard, account, payment);
    if (lovelace < MIN_OUTPUT_LOVELACE)
      throw new UserError("The smallest amount Midgard can move is 1 ADA.");
    const signed = await tx.sign.withWallet().complete();
    return {
      txHash: signed.txIdHex,
      lovelace,
      fee: tx.metadata.fee,
      submit: async () => {
        try {
          await signed.submit();
          return "accepted";
        } catch (cause) {
          if (cause instanceof ProviderError && cause.retryable)
            return "unknown";
          throw userFacing(cause);
        }
      },
    };
  });

/** The account's coins, largest first; only plain ada moves back to Cardano. */
export const coinsOf = async (
  provider: MidgardProvider,
  address: string,
): Promise<readonly Coin[]> =>
  orUserError(async () =>
    (await provider.getUtxos(address))
      .map((utxo) => ({
        txHash: utxo.txHash,
        outputIndex: utxo.outputIndex,
        lovelace: plainLovelace(utxo),
        plain: isPlain(utxo),
      }))
      .sort((left, right) => (left.lovelace < right.lovelace ? 1 : -1)),
  );
