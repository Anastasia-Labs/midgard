import { signWithdrawalBodyCbor } from "@al-ft/midgard-sdk/core";
import {
  connectMidgardNode,
  readSelectedOutput,
  type UserNode,
  withdrawalBodyCbor,
} from "@al-ft/midgard-user-cli/withdrawal-request";
import { CML } from "@lucid-evolution/lucid";

import { type Coin } from "../node-api.js";
import { type Account } from "./account.js";

/** Asks for one whole coin to be paid to a Cardano address, signed by its owner. */
export const signWithdrawal = async ({
  node,
  hubOraclePolicyId,
  account,
  coin,
  l1Address,
}: {
  readonly node: UserNode | string;
  readonly hubOraclePolicyId: string;
  readonly account: Account;
  readonly coin: Pick<Coin, "txHash" | "outputIndex">;
  readonly l1Address: string;
}): Promise<{
  readonly bodyCbor: string;
  readonly signature: readonly [publicKey: string, signature: string];
}> => {
  const valueCbor = await readSelectedOutput(
    typeof node === "string" ? await connectMidgardNode(node, fetch) : node,
    hubOraclePolicyId,
    coin,
    account.keyHash,
    new Map(),
  );
  const bodyCbor = withdrawalBodyCbor({
    l2OutRef: coin,
    owner: account.keyHash,
    valueCbor,
    l1Address,
    l1Datum: null,
  });
  const [publicKey, signature] = signWithdrawalBodyCbor(
    CML.PrivateKey.from_bech32(account.privateKey),
    bodyCbor,
  );
  return { bodyCbor, signature: [publicKey, signature] };
};
