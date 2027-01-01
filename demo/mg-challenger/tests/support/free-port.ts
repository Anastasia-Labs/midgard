import { freeLoopbackPort } from "@al-ft/midgard-test-support/free-port";

/** A loopback operations endpoint on a free port. */
export const freeOperationsEndpoint = async (): Promise<string> =>
  `http://127.0.0.1:${(await freeLoopbackPort()).toString()}`;
