import { Data } from "@lucid-evolution/lucid";

import {
  ValidationProofItemDatum,
  type ValidationProofItemDatum as ValidationProofItemDatumType,
} from "./validation-auxiliary-witness.js";

const hash32 = (value: string, label: string): string => {
  if (!/^[0-9a-f]{64}$/u.test(value)) {
    throw new Error(`${label} must be 32-byte lowercase hex`);
  }
  return value;
};

export type ValidationProofItemPublication = {
  readonly datum: ValidationProofItemDatumType;
  readonly datumCbor: string;
};

/**
 * Builds the publication a `CanonicalDecode` complete-item step reaches by
 * reference input.
 *
 * **What it publishes is the field's whole §5.1 preimage, not one item**. Under §4 a field commits to a flat
 * `blake2b_256` over its preimage bytes, so a per-item opening has nothing to be
 * checked against and the unit that authenticates is the preimage. The consuming
 * step names this UTxO by reference-input index and never a tier;
 * `canonical_decode_item_semantic_v1`'s `proof_item_from_reference` constructs
 * `Inline { preimage }` from these bytes itself, so no prover can name a carriage
 * the door was not going to hash.
 *
 * The two bindings are what make the publication non-fungible: a look-alike UTxO
 * at the same address cannot pass a preimage off as belonging to a different
 * dispute, because the door checks both against the step's pre-state.
 */
export const deriveValidationProofItemPublication = ({
  transactionId,
  transactionCommitment,
  fieldPreimage,
}: {
  readonly transactionId: string;
  readonly transactionCommitment: string;
  /** The §5.1 enveloped field preimage, lowercase hexadecimal. */
  readonly fieldPreimage: string;
}): ValidationProofItemPublication => {
  if (!/^(?:[0-9a-f]{2})*$/u.test(fieldPreimage)) {
    throw new Error(
      "validation proof field preimage must be lowercase hexadecimal CBOR",
    );
  }
  if (fieldPreimage.length === 0) {
    throw new Error("validation proof field preimage must not be empty");
  }
  const datum: ValidationProofItemDatumType = {
    version: 1n,
    transaction_id: hash32(transactionId, "validation proof transaction id"),
    transaction_commitment: hash32(
      transactionCommitment,
      "validation proof transaction commitment",
    ),
    field_preimage: fieldPreimage,
  };
  return {
    datum,
    datumCbor: Data.to(datum, ValidationProofItemDatum),
  };
};
