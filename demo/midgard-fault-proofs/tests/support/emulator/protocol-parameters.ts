import { PLUTUS_V3_CANONICAL_COST_MODEL_VIEW } from "@al-ft/midgard-core";
import {
  type CostModels,
  PROTOCOL_PARAMETERS_DEFAULT,
} from "@lucid-evolution/lucid";

import {
  VAN_ROSSEM_MAX_CPU_UNITS,
  VAN_ROSSEM_MAX_MEMORY_UNITS,
  VAN_ROSSEM_MAX_SIGNED_TX_BYTES,
} from "../../../src/proof-fit/van-rossem.js";

/**
 * Van Rossem (protocol version 11) transaction limits used by every
 * fault-proof Lucid Evolution emulator lifecycle.
 */
export const VAN_ROSSEM_TRANSACTION_LIMITS = Object.freeze({
  maxTxSize: VAN_ROSSEM_MAX_SIGNED_TX_BYTES,
  maxTxExMem: VAN_ROSSEM_MAX_MEMORY_UNITS,
  maxTxExSteps: VAN_ROSSEM_MAX_CPU_UNITS,
});

/**
 * `costModels` with the Plutus V3 entries it lacks taken from the canonical
 * view. Lucid's default Plutus V3 model stops before the protocol version 11
 * builtins (entries 297 to 349), which would leave a validator that calls
 * one unaffordable; with them it is costed as on mainnet.
 */
const withCanonicalPlutusV3Tail = (costModels: CostModels): CostModels => ({
  ...costModels,
  PlutusV3: [
    ...costModels.PlutusV3,
    ...PLUTUS_V3_CANONICAL_COST_MODEL_VIEW.slice(costModels.PlutusV3.length),
  ],
});

/**
 * The protocol version our wallet's evaluator runs scripts at: mainnet's,
 * whose Plutus V3 builtins include the protocol version 11 ones, as the
 * emulator's ledger already does. Left unset, the evaluator refuses a
 * validator that calls one.
 */
const PROTOCOL_MAJOR_VERSION = 11;

export const EMULATOR_PROTOCOL_PARAMETERS = {
  ...PROTOCOL_PARAMETERS_DEFAULT,
  protocolMajorVersion: PROTOCOL_MAJOR_VERSION,
  costModels: withCanonicalPlutusV3Tail(PROTOCOL_PARAMETERS_DEFAULT.costModels),
  ...VAN_ROSSEM_TRANSACTION_LIMITS,
  maxCollateralInputs: 3,
} as const;
