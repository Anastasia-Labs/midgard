import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Constr, Data } from "@lucid-evolution/lucid";

import { H32Schema, VerificationKeyHashSchema } from "../common.js";
import {
  MissingSignatureStep02Datum,
  type MissingSignatureStep02State,
  MissingSignatureStep04Datum,
  type MissingSignatureStep04State,
} from "./missing-signature.find-missing-required-signer-index.js";
import {
  MissingSignatureForcedSignerDatumSchema,
  MissingSignatureForcedSignerSpendRedeemerSchema,
  MissingSignatureForcedWitnessArgsSchema,
  MissingSignatureForcedWitnessStateSchema,
} from "./missing-signature.missing-signature-field-walk-checkpoint.js";
import {
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
} from "./native.js";

export type MissingSignatureSourceKind = 0n | 1n;

/**
 * 3-field `missing_signature/step_02` state written by `step_01` Arm 3
 * (`ForcedAcceptedContinue`) for `ForcedTxValid` transactions (`srcKind = 1`).
 */
export const MissingSignatureStep02ForcedAcceptedStateSchema = Data.Object({
  verified_tx_id: H32Schema,
  verified_witness_set_hash: H32Schema,
  source_kind: Data.Integer(),
});
export type MissingSignatureStep02ForcedAcceptedState = Data.Static<
  typeof MissingSignatureStep02ForcedAcceptedStateSchema
>;
export const MissingSignatureStep02ForcedAcceptedState =
  asDataType<MissingSignatureStep02ForcedAcceptedState>(
    MissingSignatureStep02ForcedAcceptedStateSchema,
  );
export const MissingSignatureStep02ForcedAcceptedDatumSchema =
  faultProofStepDatumSchema(MissingSignatureStep02ForcedAcceptedStateSchema);
export type MissingSignatureStep02ForcedAcceptedDatum = Data.Static<
  typeof MissingSignatureStep02ForcedAcceptedDatumSchema
>;
export const MissingSignatureStep02ForcedAcceptedDatum =
  asDataType<MissingSignatureStep02ForcedAcceptedDatum>(
    MissingSignatureStep02ForcedAcceptedDatumSchema,
  );

/**
 * 5-field `missing_signature/step_04` state emitted by `step_02` and preserved
 * across `step_04` `Scan` self-loops for `ForcedTxValid` (`srcKind = 1`).
 */
export const MissingSignatureStep04ForcedAcceptedStateSchema = Data.Object({
  missing_required_signer_hash: VerificationKeyHashSchema,
  verified_tx_id: H32Schema,
  verified_witness_set_hash: H32Schema,
  field_walk_checkpoint_hash: Data.Bytes(),
  source_kind: Data.Integer(),
});
export type MissingSignatureStep04ForcedAcceptedState = Data.Static<
  typeof MissingSignatureStep04ForcedAcceptedStateSchema
>;
export const MissingSignatureStep04ForcedAcceptedState =
  asDataType<MissingSignatureStep04ForcedAcceptedState>(
    MissingSignatureStep04ForcedAcceptedStateSchema,
  );
export const MissingSignatureStep04ForcedAcceptedDatumSchema =
  faultProofStepDatumSchema(MissingSignatureStep04ForcedAcceptedStateSchema);
export type MissingSignatureStep04ForcedAcceptedDatum = Data.Static<
  typeof MissingSignatureStep04ForcedAcceptedDatumSchema
>;
export const MissingSignatureStep04ForcedAcceptedDatum =
  asDataType<MissingSignatureStep04ForcedAcceptedDatum>(
    MissingSignatureStep04ForcedAcceptedDatumSchema,
  );

export type MissingSignatureStep02ResolvedState =
  MissingSignatureStep02State & {
    readonly source_kind: MissingSignatureSourceKind;
  };

export type MissingSignatureStep04ResolvedState =
  MissingSignatureStep04State & {
    readonly source_kind: MissingSignatureSourceKind;
  };

const inspectStepDatumStateFields = (
  datumCbor: string,
  label: string,
): number | null => {
  const raw = Data.from(datumCbor);
  if (!(raw instanceof Constr) || raw.index !== 0 || raw.fields.length !== 2) {
    throw new Error(`${label} datum is not a computation-thread step datum`);
  }
  const inner = raw.fields[1];
  if (!(inner instanceof Constr)) {
    throw new Error(`${label} datum option is malformed`);
  }
  if (inner.index === 1 && inner.fields.length === 0) return null;
  if (inner.index !== 0 || inner.fields.length !== 1) {
    throw new Error(`${label} datum option is malformed`);
  }
  const state = inner.fields[0];
  if (!(state instanceof Constr) || state.index !== 0) {
    throw new Error(`${label} state must be Constr 0`);
  }
  return state.fields.length;
};

const requireSourceKind = (
  value: bigint,
  label: string,
): MissingSignatureSourceKind => {
  if (value !== 0n && value !== 1n) {
    throw new Error(`${label} source_kind must be 0 or 1`);
  }
  return value;
};

/** Decodes either legacy 2-field (`source_kind = 0`) or 3-field `step_02` datum. */
export const decodeMissingSignatureStep02Datum = (
  datumCbor: string,
): {
  readonly fraud_prover: string;
  readonly data: MissingSignatureStep02ResolvedState | null;
} => {
  const arity = inspectStepDatumStateFields(
    datumCbor,
    "missing-signature step-02",
  );
  if (arity === null) {
    const decoded = Data.from(datumCbor, MissingSignatureStep02Datum);
    return { fraud_prover: decoded.fraud_prover, data: null };
  }
  if (arity === 2) {
    const decoded = Data.from(datumCbor, MissingSignatureStep02Datum);
    return {
      fraud_prover: decoded.fraud_prover,
      data: { ...decoded.data!, source_kind: 0n },
    };
  }
  if (arity === 3) {
    const decoded = Data.from(
      datumCbor,
      MissingSignatureStep02ForcedAcceptedDatum,
    );
    return {
      fraud_prover: decoded.fraud_prover,
      data: {
        ...decoded.data!,
        source_kind: requireSourceKind(
          decoded.data!.source_kind,
          "missing-signature step-02",
        ),
      },
    };
  }
  throw new Error(
    `missing-signature step-02 state must have 2 or 3 fields, got ${arity.toString()}`,
  );
};

/** Encodes legacy 2-field datum for `source_kind = 0` or 3-field for `1`. */
export const encodeMissingSignatureStep02Datum = ({
  fraud_prover,
  data,
}: {
  readonly fraud_prover: string;
  readonly data:
    | (MissingSignatureStep02State & {
        readonly source_kind?: MissingSignatureSourceKind;
      })
    | null;
}): string => {
  if (data === null) {
    return Data.to({ fraud_prover, data: null }, MissingSignatureStep02Datum);
  }
  if (data.source_kind === 1n) {
    return Data.to(
      {
        fraud_prover,
        data: {
          verified_tx_id: data.verified_tx_id,
          verified_witness_set_hash: data.verified_witness_set_hash,
          source_kind: 1n,
        },
      },
      MissingSignatureStep02ForcedAcceptedDatum,
    );
  }
  return Data.to(
    {
      fraud_prover,
      data: {
        verified_tx_id: data.verified_tx_id,
        verified_witness_set_hash: data.verified_witness_set_hash,
      },
    },
    MissingSignatureStep02Datum,
  );
};

/** Decodes either legacy 4-field (`source_kind = 0`) or 5-field `step_04` datum. */
export const decodeMissingSignatureStep04Datum = (
  datumCbor: string,
): {
  readonly fraud_prover: string;
  readonly data: MissingSignatureStep04ResolvedState | null;
} => {
  const arity = inspectStepDatumStateFields(
    datumCbor,
    "missing-signature step-04",
  );
  if (arity === null) {
    const decoded = Data.from(datumCbor, MissingSignatureStep04Datum);
    return { fraud_prover: decoded.fraud_prover, data: null };
  }
  if (arity === 4) {
    const decoded = Data.from(datumCbor, MissingSignatureStep04Datum);
    return {
      fraud_prover: decoded.fraud_prover,
      data: { ...decoded.data!, source_kind: 0n },
    };
  }
  if (arity === 5) {
    const decoded = Data.from(
      datumCbor,
      MissingSignatureStep04ForcedAcceptedDatum,
    );
    return {
      fraud_prover: decoded.fraud_prover,
      data: {
        ...decoded.data!,
        source_kind: requireSourceKind(
          decoded.data!.source_kind,
          "missing-signature step-04",
        ),
      },
    };
  }
  throw new Error(
    `missing-signature step-04 state must have 4 or 5 fields, got ${arity.toString()}`,
  );
};

/** Encodes legacy 4-field datum for `source_kind = 0` or 5-field for `1`. */
export const encodeMissingSignatureStep04Datum = ({
  fraud_prover,
  data,
}: {
  readonly fraud_prover: string;
  readonly data:
    | (MissingSignatureStep04State & {
        readonly source_kind?: MissingSignatureSourceKind;
      })
    | null;
}): string => {
  if (data === null) {
    return Data.to({ fraud_prover, data: null }, MissingSignatureStep04Datum);
  }
  if (data.source_kind === 1n) {
    return Data.to(
      {
        fraud_prover,
        data: {
          missing_required_signer_hash: data.missing_required_signer_hash,
          verified_tx_id: data.verified_tx_id,
          verified_witness_set_hash: data.verified_witness_set_hash,
          field_walk_checkpoint_hash: data.field_walk_checkpoint_hash,
          source_kind: 1n,
        },
      },
      MissingSignatureStep04ForcedAcceptedDatum,
    );
  }
  return Data.to(
    {
      fraud_prover,
      data: {
        missing_required_signer_hash: data.missing_required_signer_hash,
        verified_tx_id: data.verified_tx_id,
        verified_witness_set_hash: data.verified_witness_set_hash,
        field_walk_checkpoint_hash: data.field_walk_checkpoint_hash,
      },
    },
    MissingSignatureStep04Datum,
  );
};

export type MissingSignatureForcedSignerDatum = Data.Static<
  typeof MissingSignatureForcedSignerDatumSchema
>;

export const MissingSignatureForcedSignerDatum =
  asDataType<MissingSignatureForcedSignerDatum>(
    MissingSignatureForcedSignerDatumSchema,
  );

export type MissingSignatureForcedSignerSpendRedeemer = Data.Static<
  typeof MissingSignatureForcedSignerSpendRedeemerSchema
>;

export const MissingSignatureForcedSignerSpendRedeemer =
  asDataType<MissingSignatureForcedSignerSpendRedeemer>(
    MissingSignatureForcedSignerSpendRedeemerSchema,
  );

export const MissingSignatureForcedWitnessDatumSchema =
  faultProofStepDatumSchema(MissingSignatureForcedWitnessStateSchema);

export const MissingSignatureForcedWitnessSpendRedeemerSchema =
  faultProofStepRedeemerSchema(MissingSignatureForcedWitnessArgsSchema);

export type MissingSignatureForcedWitnessDatum = Data.Static<
  typeof MissingSignatureForcedWitnessDatumSchema
>;

export const MissingSignatureForcedWitnessDatum =
  asDataType<MissingSignatureForcedWitnessDatum>(
    MissingSignatureForcedWitnessDatumSchema,
  );

export type MissingSignatureForcedWitnessSpendRedeemer = Data.Static<
  typeof MissingSignatureForcedWitnessSpendRedeemerSchema
>;

export const MissingSignatureForcedWitnessSpendRedeemer =
  asDataType<MissingSignatureForcedWitnessSpendRedeemer>(
    MissingSignatureForcedWitnessSpendRedeemerSchema,
  );
