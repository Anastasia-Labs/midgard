import { Buffer } from "buffer";

import { UserError } from "./user-error.js";

export type Chain = typeof import("./chain/index.js");

let chain: Promise<Chain> | undefined;

/** The transaction library, fetched on first use. It expects Node's Buffer. */
export const loadChain = (): Promise<Chain> => {
  Object.assign(globalThis, { Buffer });
  chain ??= import("./chain/index.js").catch(() => {
    chain = undefined;
    throw new UserError(
      "Part of this page could not be loaded. Check your connection and try again.",
    );
  });
  return chain;
};
