import { credentialToAddress, type Network } from "@lucid-evolution/lucid";

/**
 * The address a bounty for `claimantKeyHash` is paid to: the enterprise
 * address of that key, as `operator_directory.bounty_routing_is_exact_v1`
 * requires.
 */
export const bountyClaimantAddress = (
  network: Network,
  claimantKeyHash: string,
): string =>
  credentialToAddress(network, { type: "Key", hash: claimantKeyHash });
