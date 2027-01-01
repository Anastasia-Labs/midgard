import { createHash } from "node:crypto";

import {
  type Network,
  paymentCredentialOf,
  type PrivateKey,
  type TxSignBuilder,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { TxSignError } from "../../transactions/utils.await-required-output-visibility.js";

type DerivedPaymentSigner = Readonly<{
  paymentKey: PrivateKey;
  paymentKeyHash: string;
}>;

const SIGNER_CACHE_LIMIT = 16;
const derivedSigners = new Map<string, DerivedPaymentSigner>();

const derivePaymentSigner = (
  seed: string,
  network: Network,
): DerivedPaymentSigner => {
  const key = createHash("sha256")
    .update(network)
    .update("\0")
    .update(seed)
    .digest("hex");
  const cached = derivedSigners.get(key);
  if (cached !== undefined) return cached;
  const wallet = walletFromSeed(seed, { network });
  const derived: DerivedPaymentSigner = {
    paymentKey: wallet.paymentKey,
    paymentKeyHash: paymentCredentialOf(wallet.address).hash.toLowerCase(),
  };
  if (derivedSigners.size >= SIGNER_CACHE_LIMIT) derivedSigners.clear();
  derivedSigners.set(key, derived);
  return derived;
};

/** Co-signs `txBuilder` with `celestiaAuthoritySeedPhrase` for any extra required signers distinct from `operatorKeyHash`. */
export const coSignCommitExtraSigners = ({
  txBuilder,
  extraRequiredSigners,
  operatorKeyHash,
  network,
  celestiaAuthoritySeedPhrase,
}: {
  readonly txBuilder: TxSignBuilder;
  readonly extraRequiredSigners?: readonly string[];
  readonly operatorKeyHash: string;
  readonly network: Network;
  readonly celestiaAuthoritySeedPhrase?: string;
}): Effect.Effect<void, TxSignError> => {
  const extraSigners = (extraRequiredSigners ?? []).filter(
    (keyHash) => keyHash !== operatorKeyHash,
  );
  if (extraSigners.length === 0) return Effect.void;
  return Effect.try({
    try: () => {
      const seed = (celestiaAuthoritySeedPhrase ?? "").trim();
      if (seed.length === 0) {
        throw new Error(
          `Commit requires celestia_authority signature(s) [${extraSigners.join(", ")}] distinct from operator ${operatorKeyHash}; set MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE`,
        );
      }
      const { paymentKey, paymentKeyHash } = derivePaymentSigner(seed, network);
      for (const required of extraSigners) {
        if (required !== paymentKeyHash) {
          throw new Error(
            `MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE derives ${paymentKeyHash}, not required celestia_authority ${required}`,
          );
        }
      }
      txBuilder.sign.withPrivateKey(paymentKey);
    },
    catch: (cause) =>
      new TxSignError({
        message: `Failed to co-sign commit tx with celestia_authority: ${String(cause)}`,
        cause,
        txHash: txBuilder.toHash(),
      }),
  });
};
