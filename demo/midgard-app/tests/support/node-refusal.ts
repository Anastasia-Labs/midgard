import { OgmiosJsonRpcError } from "@lucid-evolution/lucid";

/** How the Cardano node, through Ogmios, answers a transaction it refuses. */
export const nodeRefusal = () =>
  new OgmiosJsonRpcError({
    code: 3117,
    message: "The transaction contains unknown UTxO references as inputs.",
    method: "submitTransaction",
    id: null,
  });
