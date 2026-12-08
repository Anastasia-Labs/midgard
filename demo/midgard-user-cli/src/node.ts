/**
 * What a withdrawal reads from L2, all from a node's public HTTP API through
 * lucid-midgard's provider: the deployment the node serves, the selected
 * output (or every output at the wallet's address), and the status of the
 * transaction that produced it.
 */
import {
  type MidgardDepositStatus,
  MidgardNodeProvider,
  type MidgardWithdrawalStatus,
} from "@al-ft/lucid-midgard";
import { type Assets, type OutRef } from "@lucid-evolution/lucid";

export type UserNodeUtxo = {
  readonly address: string;
  readonly assets: Assets;
};

export type UserNode = {
  /** The hub-oracle policy id the node reports, when it reports one. */
  readonly hubOraclePolicyId: () => Promise<string | undefined>;
  readonly utxoByOutRef: (outRef: OutRef) => Promise<UserNodeUtxo | undefined>;
  readonly utxosAt: (
    address: string,
  ) => Promise<readonly (OutRef & { readonly assets: Assets })[]>;
  /** The exact status kind (`committed`, `not_found`, `accepted`, …). */
  readonly txStatus: (txHash: string) => Promise<string>;
  /** Maps derived L2 bridged policy IDs back to their L1 policy IDs. */
  readonly bridgedPolicies?: (
    l2PolicyIds: readonly string[],
  ) => Promise<Readonly<Record<string, string>>>;
  /** Looks up withdrawal inclusion status and counted-MPF membership proof. */
  readonly withdrawalStatus?: (
    eventIdHex: string,
  ) => Promise<MidgardWithdrawalStatus | undefined>;
  /** Looks up deposit inclusion status and counted-MPF membership proof. */
  readonly depositStatus?: (
    eventIdHex: string,
  ) => Promise<MidgardDepositStatus | undefined>;
};

export const connectMidgardNode = async (
  endpoint: string,
  fetchImpl: typeof fetch,
): Promise<UserNode> => {
  const provider = await MidgardNodeProvider.create({
    endpoint,
    fetch: fetchImpl,
  });
  return {
    hubOraclePolicyId: async () =>
      (await provider.getProtocolInfo()).hubOraclePolicyId,
    utxoByOutRef: async (outRef) => {
      const utxo = await provider.getUtxoByOutRef(outRef);
      return utxo === undefined
        ? undefined
        : { address: utxo.output.address, assets: utxo.output.assets };
    },
    utxosAt: async (address) =>
      (await provider.getUtxos(address)).map(
        ({ txHash, outputIndex, output }) => ({
          txHash,
          outputIndex,
          assets: output.assets,
        }),
      ),
    txStatus: async (txHash) => (await provider.getTxStatus(txHash)).kind,
    bridgedPolicies: async (l2PolicyIds) =>
      provider.getBridgedPolicies(l2PolicyIds),
    withdrawalStatus: async (eventIdHex) =>
      provider.getWithdrawalStatus(eventIdHex),
    depositStatus: async (eventIdHex) => provider.getDepositStatus(eventIdHex),
  };
};
