import { type BuiltTransaction, type WalletCoins } from "../../shared/api.js";
import { type Activity, type CardanoEvent } from "../activity.js";
import { appApi } from "../app-api.js";
import { sendRecorded } from "../asked.js";
import { askWallet } from "../cardano-wallet.js";
import { formatDuration } from "../format.js";
import { type ConnectedWallet, readWalletCoins } from "../session.js";
import { NoAnswerError, UserError } from "../user-error.js";

const MAX_WAITS = 5;

/** Someone else's transfer can be in the way for some minutes: wait it out. */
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
      onStep(
        `Another transfer is just being recorded. Yours is next, in about ${formatDuration(cause.retryAfterMs)}`,
      );
      await new Promise((resolve) => setTimeout(resolve, cause.retryAfterMs));
    }
  }
};

/**
 * Builds a Cardano transaction for the wallet, has the wallet sign it, and
 * sends it, recorded for the account it is about. When nobody confirmed the
 * last step it still counts as sent: its progress tells whether it arrived.
 */
export const sendFromWallet = async ({
  wallet,
  address,
  build,
  describe,
  onStep,
}: {
  readonly wallet: ConnectedWallet;
  readonly address: string;
  readonly build: (coins: WalletCoins) => Promise<BuiltTransaction>;
  readonly describe: (
    event: CardanoEvent & { readonly at: number },
  ) => Activity;
  readonly onStep: (step: string) => void;
}): Promise<BuiltTransaction> => {
  onStep("Preparing the transaction");
  const coins = await readWalletCoins(wallet);
  const built = await patiently(() => build(coins), onStep);
  onStep(`Waiting for you to approve in ${wallet.name}`);
  const witnessSet = await askWallet(wallet.name, () =>
    wallet.api.signTx(built.txCbor, true),
  );
  onStep("Sending it to Cardano");
  const activity = describe({
    at: Date.now(),
    eventId: built.eventId,
    l1TxHash: built.txHash,
    inclusionTime: built.inclusionTime,
    expiresAt: built.expiresAt,
  });
  await sendRecorded(address, activity, async () => {
    try {
      await patiently(
        () => appApi.submit({ txHash: built.txHash, witnessSet }),
        onStep,
      );
    } catch (cause) {
      if (!(cause instanceof NoAnswerError)) throw cause;
    }
  });
  return built;
};
