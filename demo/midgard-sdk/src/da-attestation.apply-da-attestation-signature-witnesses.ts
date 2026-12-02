import { Data as EffectData, Effect } from "effect";

import { type GenericErrorFields } from "./common.js";
import {
  type DaParamsDatum,
  SIGNATURE_HEX_LENGTH,
  VERIFICATION_KEY_HEX_LENGTH,
} from "./da-attestation.da-attestation-is-stranded.js";

/**
 * Why a DA signature witness encoding or committee check refused.
 */
export type DaAttestationBuildFailureReason =
  | "duplicate_signature_witness"
  | "invalid_committee_bytes"
  | "invalid_signature_hex"
  | "invalid_signer_index"
  | "signer_outside_committee"
  | "threshold_not_reached";

export class DaAttestationBuildError extends EffectData.TaggedError(
  "DaAttestationBuildError",
)<GenericErrorFields & { readonly reason: DaAttestationBuildFailureReason }> {}

export type DaAttestationSignatureWitness = {
  readonly signerIndex: number;
  readonly signatureHex: string;
};

export const failBuild = (
  reason: DaAttestationBuildFailureReason,
  message: string,
  cause: unknown,
): Effect.Effect<never, DaAttestationBuildError> =>
  Effect.fail(new DaAttestationBuildError({ reason, message, cause }));

const isHexOfLength = (value: string, length: number): boolean =>
  value.length === length && /^[0-9a-fA-F]*$/.test(value);

const validateSignerIndex = (
  signerIndex: number,
): Effect.Effect<void, DaAttestationBuildError> =>
  Number.isInteger(signerIndex) && signerIndex >= 0 && signerIndex <= 255
    ? Effect.void
    : failBuild(
        "invalid_signer_index",
        "Invalid DA signer index",
        `signer_index=${signerIndex.toString()}`,
      );

const validateSignatureHex = (
  signatureHex: string,
): Effect.Effect<void, DaAttestationBuildError> =>
  isHexOfLength(signatureHex, SIGNATURE_HEX_LENGTH)
    ? Effect.void
    : failBuild(
        "invalid_signature_hex",
        "Invalid DA signature witness",
        `expected_hex_chars=${SIGNATURE_HEX_LENGTH.toString()},actual_hex_chars=${signatureHex.length.toString()}`,
      );

export const committeeSizeFromParamsDatum = (
  daParamsDatum: DaParamsDatum,
): Effect.Effect<number, DaAttestationBuildError> => {
  if (!/^[0-9a-fA-F]*$/.test(daParamsDatum.committee)) {
    return failBuild(
      "invalid_committee_bytes",
      "Invalid DA committee bytes",
      "committee is not hex",
    );
  }
  if (daParamsDatum.committee.length % VERIFICATION_KEY_HEX_LENGTH !== 0) {
    return failBuild(
      "invalid_committee_bytes",
      "Invalid DA committee bytes",
      `hex_chars=${daParamsDatum.committee.length.toString()}`,
    );
  }
  return Effect.succeed(
    daParamsDatum.committee.length / VERIFICATION_KEY_HEX_LENGTH,
  );
};

/**
 * Pack Ed25519 committee signature witnesses as strictly ascending 65-byte
 * `(signer_index_u8 || sig_64B)` entries for `CommitteeDaProof.signatures`.
 */
export const encodeDaAttestationSignatureWitnesses = (
  witnesses: readonly DaAttestationSignatureWitness[],
): Effect.Effect<string, DaAttestationBuildError> =>
  Effect.gen(function* () {
    const seen = new Set<number>();
    const sorted = [...witnesses].sort(
      (left, right) => left.signerIndex - right.signerIndex,
    );
    const chunks: string[] = [];
    for (const witness of sorted) {
      yield* validateSignerIndex(witness.signerIndex);
      yield* validateSignatureHex(witness.signatureHex);
      if (seen.has(witness.signerIndex)) {
        return yield* failBuild(
          "duplicate_signature_witness",
          "Duplicate DA signature witness",
          `signer_index=${witness.signerIndex.toString()}`,
        );
      }
      seen.add(witness.signerIndex);
      chunks.push(
        `${witness.signerIndex.toString(16).padStart(2, "0")}${witness.signatureHex.toLowerCase()}`,
      );
    }
    return chunks.join("");
  });
