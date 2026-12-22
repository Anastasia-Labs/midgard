/** What the chain library and the node refuse, in words a person can act on. */
import { InsufficientFundsError, ProviderError } from "@al-ft/lucid-midgard";

import { UserError } from "../user-error.js";

const plainWords = (cause: unknown): unknown => {
  if (cause instanceof InsufficientFundsError)
    return new UserError(
      "You do not have enough ADA for that amount plus the network fee.",
    );
  if (cause instanceof ProviderError)
    return new UserError(
      "Midgard could not answer that right now. Please try again in a moment.",
    );
  // By name: the class's own entry point does not load in a browser.
  if (cause instanceof Error && cause.name === "UserCliRefusal")
    return new UserError(
      "This amount cannot be moved right now: it was spent, or no block on Cardano holds it yet. Please try again in a few minutes.",
    );
  return cause;
};

export const inPlainWords = async <T>(work: () => Promise<T>): Promise<T> => {
  try {
    return await work();
  } catch (cause) {
    throw plainWords(cause);
  }
};
