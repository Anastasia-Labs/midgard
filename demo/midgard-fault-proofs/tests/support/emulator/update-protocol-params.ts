import {
  appendProtocolParamsUpdate,
  type MidgardProtocolParams,
  type MidgardValidators,
  readProtocolParams,
  scriptRewardAddress,
} from "@al-ft/midgard-sdk/core";
import {
  type LucidEvolution,
  paymentCredentialOf,
} from "@lucid-evolution/lucid";

import { network } from "./blueprints.js";

/** Submit the first UpdateParameters vote in a one-owner emulator deployment. */
export const updateProtocolParams = async (
  lucid: LucidEvolution,
  contracts: Pick<
    MidgardValidators,
    "protocolParams" | "protocolParamsUpdater"
  >,
  changes: Partial<
    Pick<
      MidgardProtocolParams,
      "protocol_treasury_credential" | "operator_allow_list"
    >
  >,
) => {
  const { protocolParams, protocolParamsUpdater } = contracts;
  const reward = scriptRewardAddress(
    network,
    protocolParamsUpdater.withdrawalScript,
  );
  const registration = await lucid
    .newTx()
    .register.Stake(reward)
    .complete({ localUPLCEval: true });
  await lucid.awaitTx(
    await (await registration.sign.withWallet().complete()).submit(),
  );
  const { utxo } = await readProtocolParams(lucid, protocolParams.policyId);
  const signer = paymentCredentialOf(await lucid.wallet().address()).hash;
  const update = await appendProtocolParamsUpdate(
    lucid.newTx(),
    contracts,
    utxo,
    reward,
    changes,
    [signer],
  ).complete({ localUPLCEval: true });
  await lucid.awaitTx(
    await (await update.sign.withWallet().complete()).submit(),
  );
};
