import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { canonicalSlotConfigForLucid } from "../../src/lucid-time.js";
import { NodeConfig } from "../../src/services/config.make-config.js";
import { Lucid } from "../../src/services/lucid.js";
import { MidgardContracts } from "../../src/services/midgard-contracts.make-midgard-contract-runtime.js";

const policyId = "ef".repeat(28);
export const feeContracts = MidgardContracts.make({
  protocolParams: { policyId },
} as never);
export const feeUtxo =
  ({ minFeeA, minFeeB }: SDK.ProtocolFees) =>
  async () => ({
    assets: { [SDK.protocolParamsUnit(policyId)]: 1n },
    datum: Data.to(
      {
        updater_script_hash: policyId,
        updater_data: Data.from(Data.void()),
        min_fee_a: minFeeA,
        min_fee_b: minFeeB,
        pending_fee_update: null,
        protocol_treasury_credential: { ScriptCredential: [policyId] },
        operator_allow_list: null,
      },
      SDK.MidgardProtocolParams,
    ),
  });
export const submittedTxRules = Effect.gen(function* () {
  const config = yield* NodeConfig;
  return {
    expectedNetworkId: 0n,
    minFeeA: config.MIN_FEE_A,
    minFeeB: config.MIN_FEE_B,
    slotConfig: canonicalSlotConfigForLucid((yield* Lucid).api),
  };
});
