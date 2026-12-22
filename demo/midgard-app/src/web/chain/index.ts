/**
 * Everything that needs the transaction library and its WebAssembly. Load it
 * through `loadChain`, never directly: it is most of the site's weight.
 */
import { MidgardNodeProvider } from "@al-ft/lucid-midgard";

import { config } from "../config.js";

export {
  type Account,
  accountFromBackup,
  accountFromSignature,
  type DataSignature,
} from "./account.js";
export * from "./decode.js";
export { readRecipient, type Recipient } from "./recipient.js";
export {
  coinsOf,
  MIN_OUTPUT_LOVELACE,
  type PreparedPayment,
  preparePayment,
} from "./transfer.js";
export { signWithdrawal } from "./withdrawal.js";

let provider: Promise<MidgardNodeProvider> | undefined;

/** One connection to the node; a failed one is tried again next time. */
export const midgardProvider = (): Promise<MidgardNodeProvider> => {
  provider ??= MidgardNodeProvider.create({ endpoint: config.nodeUrl }).catch(
    (cause: unknown) => {
      provider = undefined;
      throw cause;
    },
  );
  return provider;
};
