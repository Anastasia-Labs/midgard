/** The keys of a Cardano wallet, answering what CIP-30 wallets answer. */
import {
  CML,
  credentialToRewardAddress,
  getAddressDetails,
  signData,
  toHex,
} from "@lucid-evolution/lucid";

import { type AppConfig } from "../../src/shared/api.js";
import { accountMessage } from "../../src/web/account-message.js";
import {
  type Account,
  accountFromSignature,
} from "../../src/web/chain/account.js";

export const testConfig = {
  network: "Preprod",
  origin: "https://app.example.org",
  nodeUrl: "https://node.example.org",
  hubOraclePolicyId: "ab".repeat(28),
  timing: { blockMaturityMs: 604_800_000, eventWaitMs: 1_800_000 },
  faucet: null,
} satisfies AppConfig;

/** `fill` picks the wallet: the same byte is always the same stake key. */
export const stakeWallet = (fill: number) => {
  const key = CML.PrivateKey.from_normal_bytes(new Uint8Array(32).fill(fill));
  const rewardAddress = getAddressDetails(
    credentialToRewardAddress("Preprod", {
      type: "Key",
      hash: key.to_public().hash().to_hex(),
    }),
  ).address.hex;
  return {
    rewardAddress,
    sign: (message: string) =>
      signData(
        rewardAddress,
        toHex(new TextEncoder().encode(message)),
        key.to_bech32(),
      ),
  };
};

export const openAccount = (
  fill: number,
  config: AppConfig = testConfig,
): Promise<Account> => {
  const wallet = stakeWallet(fill);
  return accountFromSignature(
    config,
    wallet.rewardAddress,
    wallet.sign(accountMessage(config)),
  );
};
