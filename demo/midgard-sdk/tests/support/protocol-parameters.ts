import { PLUTUS_V3_CANONICAL_COST_MODEL_VIEW } from "@al-ft/midgard-core";
import type { TxSigned } from "@lucid-evolution/lucid";
import { PROTOCOL_PARAMETERS_DEFAULT } from "@lucid-evolution/lucid";
import { expect } from "vitest";

/** Mainnet-shaped limits: protocol version 11 builtins costed, Van Rossem
 * transaction size and execution budgets. */
export const PV11_PROTOCOL_PARAMETERS = {
  ...PROTOCOL_PARAMETERS_DEFAULT,
  protocolMajorVersion: 11,
  costModels: {
    ...PROTOCOL_PARAMETERS_DEFAULT.costModels,
    PlutusV3: [
      ...PROTOCOL_PARAMETERS_DEFAULT.costModels.PlutusV3,
      ...PLUTUS_V3_CANONICAL_COST_MODEL_VIEW.slice(
        PROTOCOL_PARAMETERS_DEFAULT.costModels.PlutusV3.length,
      ),
    ],
  },
  maxTxSize: 16_384,
  maxTxExMem: 16_500_000n,
  maxTxExSteps: 10_000_000_000n,
  maxCollateralInputs: 3,
};

export const checkBudget = (signed: TxSigned) => {
  const tx = signed.toTransaction();
  const redeemers = tx.witness_set().redeemers()!.to_flat_format();
  let memory = 0n,
    steps = 0n;
  for (let i = 0; i < redeemers.len(); i++) {
    memory += redeemers.get(i).ex_units().mem();
    steps += redeemers.get(i).ex_units().steps();
  }
  expect(tx.to_cbor_bytes().length).toBeLessThanOrEqual(
    PV11_PROTOCOL_PARAMETERS.maxTxSize,
  );
  expect(memory).toBeLessThanOrEqual(PV11_PROTOCOL_PARAMETERS.maxTxExMem);
  expect(steps).toBeLessThanOrEqual(PV11_PROTOCOL_PARAMETERS.maxTxExSteps);
};
