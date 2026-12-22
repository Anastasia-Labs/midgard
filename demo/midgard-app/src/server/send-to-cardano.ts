import { OgmiosJsonRpcError, type TxSigned } from "@lucid-evolution/lucid";
import { Either } from "effect";

/**
 * Submits a signed transaction. "refused" is the node's own answer, so nothing
 * was spent. After any other failure, such as a timeout, the transaction may
 * have reached Cardano: that is "unknown".
 */
export const sendToCardano = async (
  signed: TxSigned,
): Promise<"accepted" | "refused" | "unknown"> => {
  const sent = await signed.submitSafe();
  if (Either.isRight(sent)) return "accepted";
  const { cause } = sent.left;
  console.error(`could not submit ${signed.toHash()}:`, cause);
  return cause instanceof OgmiosJsonRpcError ? "refused" : "unknown";
};
