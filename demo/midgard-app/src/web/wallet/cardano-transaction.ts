import { type BuiltTransaction, type WalletCoins } from "../../shared/api.js";
import { appApi } from "../app-api.js";
import { askWallet } from "../cardano-wallet.js";
import { type ConnectedWallet, readWalletCoins } from "../session.js";
import { NoAnswerError, UserError } from "../user-error.js";

const MAX_WAITS = 5;

/** Someone else's transfer can be in the way for some seconds: wait it out. */
const patiently = async <T>(
  attempt: () => Promise<T>,
  onStep: (step: string) => void,
): Promise<T> => {
  for (let waits = 0; ; waits += 1) {
    try {
      return await attempt();
    } catch (cause) {
      if (
        !(cause instanceof UserError) ||
        cause.retryAfterMs === undefined ||
        waits === MAX_WAITS
      )
        throw cause;
      onStep("Another transfer is just being recorded. Yours is next");
      await new Promise((resolve) => setTimeout(resolve, cause.retryAfterMs));
    }
  }
};

/**
 * Builds a Cardano transaction for the wallet, has the wallet sign it, and
 * sends it. When nobody confirmed the last step the transaction still counts
 * as sent: its progress then tells whether it arrived.
 */
export const sendFromWallet = async (
  wallet: ConnectedWallet,
  build: (coins: WalletCoins) => Promise<BuiltTransaction>,
  onStep: (step: string) => void,
): Promise<BuiltTransaction> => {
  onStep("Preparing the transaction");
  const coins = await readWalletCoins(wallet);
  const built = await patiently(() => build(coins), onStep);
  onStep(`Waiting for you to approve in ${wallet.name}`);
  const witnessSet = await askWallet(wallet.name, () =>
    wallet.api.signTx(built.txCbor, true),
  );
  onStep("Sending it to Cardano");
  try {
    await patiently(
      () => appApi.submit({ txHash: built.txHash, witnessSet }),
      onStep,
    );
  } catch (cause) {
    if (!(cause instanceof NoAnswerError)) throw cause;
  }
  return built;
};
