import { encodeCommitteeDaVerifierRedeemerHex } from "./engine/committee-commitment.js";
import type {
  DaAvailabilityCommitmentData,
  DaCommitProof,
  DaOutRef,
} from "./types.js";

/** What a seal resolves with at threshold: plain data, so it can cross a
 * thread. `daBlobClientCommitProof` turns it into the commit proof. */
export type DaBlobClientProof = {
  /** Lowercase hex of the 28-byte header hash. */
  readonly headerHash: string;
  /** `commitment_hash_v1` of `commitment`. */
  readonly daCommitment: Uint8Array;
  readonly commitment: DaAvailabilityCommitmentData;
  /** 65-byte witnesses in ascending signer index. */
  readonly packedWitnesses: Uint8Array;
  readonly daParamsOutRef: DaOutRef;
  readonly poolOutRef: DaOutRef;
};

/** Build the verifier redeemer from the quorum over a sealed block. */
export const daBlobClientCommitProof = (
  proof: DaBlobClientProof,
  verifierScriptHash: string,
): DaCommitProof => ({
  scheme: "committee-v1",
  daCommitment: Buffer.from(proof.daCommitment),
  verifierScriptHash: verifierScriptHash.toLowerCase(),
  extraRefInputs: [proof.daParamsOutRef, proof.poolOutRef],
  encodeVerifierRedeemer: (layout) =>
    encodeCommitteeDaVerifierRedeemerHex({
      headerHash: proof.headerHash,
      daCommitment: proof.daCommitment,
      availabilityCommitment: proof.commitment,
      daParamsRefInputIndex: layout.refInputIndexOf(proof.daParamsOutRef),
      poolRefInputIndex: layout.refInputIndexOf(proof.poolOutRef),
      packedSignatures: proof.packedWitnesses,
    }),
});
