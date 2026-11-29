import type { MidgardConsensusProfile } from "@al-ft/midgard-core/consensus-profile";
import { encodeTransactionRootValue } from "@al-ft/midgard-fault-proofs/block-replay";

const derived = new WeakMap<
  Uint8Array,
  { readonly profile: MidgardConsensusProfile; readonly value: Buffer }
>();

/**
 * The value a transaction has in the block's transaction root. It depends on
 * the transaction's bytes and the consensus profile only, and one commit needs
 * it when planning the block, building the transaction trie and at both DA
 * size checks, so it is derived once for each transaction buffer.
 */
export const transactionRootValue = (
  txCbor: Buffer,
  profile: MidgardConsensusProfile,
): Buffer => {
  const known = derived.get(txCbor);
  if (known !== undefined && known.profile === profile) return known.value;
  const value = encodeTransactionRootValue(txCbor, profile);
  derived.set(txCbor, { profile, value });
  return value;
};
