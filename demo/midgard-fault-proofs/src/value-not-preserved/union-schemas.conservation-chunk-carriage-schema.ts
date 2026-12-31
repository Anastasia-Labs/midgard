import { asDataType } from "@al-ft/midgard-core/lucid-data";
import {
  EventToStepMembershipProofSchema,
  faultProofStepRedeemerSchema,
  ForcedLeafMembershipV1Schema,
  HeaderSchema,
  NativeTxInclusionCarriageSchema,
  ProofSchema,
  TransitionTraceMembershipProofSchema,
} from "@al-ft/midgard-sdk/core";
import { FieldOpeningSchema } from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

import {
  ConservationAssetActionSchema,
  ConservationDeltaWitnessSchema,
} from "./union-schemas.conservation-asset-action-schema.js";

export const ConservationChunkCarriageSchema = Data.Enum([
  Data.Object({
    InlineChunks: Data.Object({ chunks: Data.Array(Data.Bytes()) }),
  }),
  Data.Object({
    ReferencedChunks: Data.Object({
      reference_indices: Data.Array(Data.Integer()),
    }),
  }),
]);

export type ConservationChunkCarriage = Data.Static<
  typeof ConservationChunkCarriageSchema
>;

export const ConservationChunkCarriage = asDataType<ConservationChunkCarriage>(
  ConservationChunkCarriageSchema,
);

export const ConservationForcedSourceArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  header: HeaderSchema,
  membership: ForcedLeafMembershipV1Schema,
});

export type ConservationForcedSourceArgs = Data.Static<
  typeof ConservationForcedSourceArgsSchema
>;

export const ConservationForcedSourceArgs =
  asDataType<ConservationForcedSourceArgs>(ConservationForcedSourceArgsSchema);

export const ConservationEventArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  membership: EventToStepMembershipProofSchema,
});

export type ConservationEventArgs = Data.Static<
  typeof ConservationEventArgsSchema
>;

export const ConservationEventArgs = asDataType<ConservationEventArgs>(
  ConservationEventArgsSchema,
);

export const ConservationPreStateArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  membership: TransitionTraceMembershipProofSchema,
});

export type ConservationPreStateArgs = Data.Static<
  typeof ConservationPreStateArgsSchema
>;

export const ConservationPreStateArgs = asDataType<ConservationPreStateArgs>(
  ConservationPreStateArgsSchema,
);

export const ConservationInputsArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  opening: FieldOpeningSchema,
});

export type ConservationInputsArgs = Data.Static<
  typeof ConservationInputsArgsSchema
>;

export const ConservationInputsArgs = asDataType<ConservationInputsArgs>(
  ConservationInputsArgsSchema,
);

export const ConservationInputValueArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  descriptor_cbor: Data.Bytes(),
  proof: ProofSchema,
});

export type ConservationInputValueArgs = Data.Static<
  typeof ConservationInputValueArgsSchema
>;

export const ConservationInputValueArgs =
  asDataType<ConservationInputValueArgs>(ConservationInputValueArgsSchema);

export const ConservationAssetsArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  action: ConservationAssetActionSchema,
});

export type ConservationAssetsArgs = Data.Static<
  typeof ConservationAssetsArgsSchema
>;

export const ConservationAssetsArgs = asDataType<ConservationAssetsArgs>(
  ConservationAssetsArgsSchema,
);

export const ConservationFieldGrammarArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  opening: FieldOpeningSchema,
  checkpoint_bytes: Data.Bytes(),
});

export type ConservationFieldGrammarArgs = Data.Static<
  typeof ConservationFieldGrammarArgsSchema
>;

export const ConservationFieldGrammarArgs =
  asDataType<ConservationFieldGrammarArgs>(ConservationFieldGrammarArgsSchema);

export const ConservationOutputsArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  opening: FieldOpeningSchema,
  checkpoint_bytes: Data.Bytes(),
});

export type ConservationOutputsArgs = Data.Static<
  typeof ConservationOutputsArgsSchema
>;

export const ConservationOutputsArgs = asDataType<ConservationOutputsArgs>(
  ConservationOutputsArgsSchema,
);

export const ConservationOutputScanArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  carriage: ConservationChunkCarriageSchema,
  budget: Data.Integer(),
});

export type ConservationOutputScanArgs = Data.Static<
  typeof ConservationOutputScanArgsSchema
>;

export const ConservationOutputScanArgs =
  asDataType<ConservationOutputScanArgs>(ConservationOutputScanArgsSchema);

export const ConservationMintArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  opening: FieldOpeningSchema,
  checkpoint_bytes: Data.Bytes(),
});

export type ConservationMintArgs = Data.Static<
  typeof ConservationMintArgsSchema
>;

export const ConservationMintArgs = asDataType<ConservationMintArgs>(
  ConservationMintArgsSchema,
);

export const ConservationUpdateArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  old_delta: Data.Integer(),
  proof: ProofSchema,
  opening: Data.Bytes(),
});

export type ConservationUpdateArgs = Data.Static<
  typeof ConservationUpdateArgsSchema
>;

export const ConservationUpdateArgs = asDataType<ConservationUpdateArgs>(
  ConservationUpdateArgsSchema,
);

export const ConservationTerminalArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  fraud_proof_mint_redeemer_index: Data.Integer(),
  witness: Data.Nullable(ConservationDeltaWitnessSchema),
});

export type ConservationTerminalArgs = Data.Static<
  typeof ConservationTerminalArgsSchema
>;

export const ConservationTerminalArgs = asDataType<ConservationTerminalArgs>(
  ConservationTerminalArgsSchema,
);

export const ConservationTerminalRedeemerSchema = faultProofStepRedeemerSchema(
  ConservationTerminalArgsSchema,
);

export type ConservationTerminalRedeemer = Data.Static<
  typeof ConservationTerminalRedeemerSchema
>;

export const ConservationTerminalRedeemer =
  asDataType<ConservationTerminalRedeemer>(ConservationTerminalRedeemerSchema);

export const ConservationAcceptedSourceRedeemerSchema =
  faultProofStepRedeemerSchema(NativeTxInclusionCarriageSchema);

export type ConservationAcceptedSourceRedeemer = Data.Static<
  typeof ConservationAcceptedSourceRedeemerSchema
>;

export const ConservationAcceptedSourceRedeemer =
  asDataType<ConservationAcceptedSourceRedeemer>(
    ConservationAcceptedSourceRedeemerSchema,
  );
