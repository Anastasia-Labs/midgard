import type { FactStore, OutRef } from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/da";
import { Data, getAddressDetails } from "@lucid-evolution/lucid";

import type { CommitteeConfig } from "../config.committee-config.js";

export type OnChainDaParams = {
  readonly outRef: OutRef;
  readonly committeeHex: string;
  readonly committeeSignersHash: string;
  readonly threshold: number;
  readonly ownerCount: number;
  readonly updateThreshold: number;
};

export interface DaAttestationChainReader {
  fetchDaParams(): Promise<OnChainDaParams>;
}

const safeNumber = (value: bigint, label: string): number => {
  if (value < 0n || value > BigInt(Number.MAX_SAFE_INTEGER)) {
    throw new Error(`${label} is outside safe integer range`);
  }
  return Number(value);
};

/** Read the DA parameters from the follower's live governor output. */
export const followerDaAttestationReader = (
  store: Pick<FactStore, "liveUtxos">,
  config: Pick<
    CommitteeConfig,
    "daParamsGovernorPolicyId" | "daParamsGovernorAddress"
  >,
): DaAttestationChainReader => ({
  fetchDaParams: async () => {
    const read = await store.liveUtxos({
      by: "unit",
      policyId: Buffer.from(config.daParamsGovernorPolicyId, "hex"),
      assetName: Buffer.from(SDK.DA_PARAMS_ASSET_NAME, "hex"),
    });
    if (read.kind !== "ok") {
      throw new Error(`DA params read refused: ${read.kind}: ${read.detail}`);
    }
    const address = Buffer.from(
      getAddressDetails(config.daParamsGovernorAddress).address.hex,
      "hex",
    );
    const rows = read.utxos.filter((row) => row.output.address.equals(address));
    if (rows.length !== 1) {
      throw new Error(
        `expected exactly one DA params UTxO, found ${rows.length.toString()}`,
      );
    }
    const { outRef, output } = rows[0]!;
    if (output.datum === null) {
      throw new Error(
        `DA params UTxO ${outRef.txHash.toString("hex")}#${outRef.index.toString()} has no inline datum`,
      );
    }
    const datum = Data.from(output.datum.toString("hex"), SDK.DaParamsDatum);
    return {
      outRef,
      committeeHex: datum.committee,
      committeeSignersHash: datum.committee_signers_hash,
      threshold: safeNumber(datum.da_threshold, "DA threshold"),
      ownerCount: datum.owners.length,
      updateThreshold: safeNumber(
        datum.update_threshold,
        "DA update threshold",
      ),
    };
  },
});
