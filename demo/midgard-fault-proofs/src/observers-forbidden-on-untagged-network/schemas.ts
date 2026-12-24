import {
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
} from "@al-ft/midgard-sdk/core";
import {
  FieldOpeningSchema,
  ProofThreadSubjectSourceSchema,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

import { ObserversForbiddenStateSchema } from "./family.js";

export const ObserversForbiddenStep01ArgsSchema = Data.Object({
  source: ProofThreadSubjectSourceSchema,
});
export const ObserversForbiddenStep01RedeemerSchema =
  faultProofStepRedeemerSchema(ObserversForbiddenStep01ArgsSchema);

export const ObserversForbiddenStep02DatumSchema = faultProofStepDatumSchema(
  ObserversForbiddenStateSchema,
);
export const ObserversForbiddenStep02ArgsSchema = Data.Enum([
  Data.Object({
    Full: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      fraud_proof_mint_redeemer_index: Data.Integer(),
      observer_opening: FieldOpeningSchema,
    }),
  }),
  Data.Object({
    ShortCircuit: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      fraud_proof_mint_redeemer_index: Data.Integer(),
      native_tx_compact_cbor: Data.Bytes(),
    }),
  }),
]);
export const ObserversForbiddenStep02RedeemerSchema =
  faultProofStepRedeemerSchema(ObserversForbiddenStep02ArgsSchema);
