import { encodeCborUnsigned } from "@al-ft/midgard-core/codec/cbor";
import {
  buildDaCommitmentV1,
  type DaCommitmentV1Build,
  DaCommitmentV1Error,
} from "@al-ft/midgard-core/da-commitment";
import {
  ledgerEd25519SignatureReady,
  verifyLedgerEd25519Signature,
} from "@al-ft/midgard-core/ed25519-ledger-signature";
import { blake2b } from "@noble/hashes/blake2.js";

import { DaError } from "../errors.js";
import type {
  DaAvailabilityCommitmentData,
  DaChallengeStatus,
  DaResponseGeometry,
} from "../types.js";
import { hexBytes, plutusConstr, serialisePlutusData } from "./plutus-data.js";

const ATTESTATION_DOMAIN = Buffer.from(
  "MidgardDaAvailabilityAttestationV1",
  "ascii",
);
const PUBLISHED_TERMINAL_DOMAIN = Buffer.from(
  "MidgardDaAvailabilityPublishedV1",
  "ascii",
);

const HASH_32 = /^[0-9a-f]{64}$/u;

const hashDomain = (domain: Buffer, dataCbor: Buffer): Buffer =>
  Buffer.from(blake2b(Buffer.concat([domain, dataCbor]), { dkLen: 32 }));

type CommitteeCommitmentInput = {
  readonly deploymentIdentity: string;
  readonly headerHash: string;
  readonly payload: Uint8Array;
  readonly responseGeometry: DaResponseGeometry;
};

/** `CommitmentV1` of `payload` with its CBOR and hash; ids are accepted in either case. */
const buildCommitment = (
  input: CommitteeCommitmentInput,
): DaCommitmentV1Build => {
  try {
    return buildDaCommitmentV1({
      deploymentIdentity: input.deploymentIdentity.toLowerCase(),
      headerHash: input.headerHash.toLowerCase(),
      blobs: [input.payload],
      geometry: input.responseGeometry,
    });
  } catch (error) {
    if (error instanceof DaCommitmentV1Error) {
      throw new DaError("invalid_input", error.message);
    }
    throw error;
  }
};

/** Pure Lucid-free builder for canonical `CommitmentV1` matching Aiken & SDK byte-for-byte. */
export const buildCommitteeCommitment = (
  input: CommitteeCommitmentInput,
): DaAvailabilityCommitmentData => buildCommitment(input).commitment;

const commitmentToPlutusData = (commitment: DaAvailabilityCommitmentData) =>
  plutusConstr(0, [
    commitment.version,
    hexBytes(commitment.deployment_identity),
    hexBytes(commitment.header_hash),
    commitment.payload_byte_length,
    plutusConstr(0, [
      commitment.response_geometry.chunk_byte_length,
      commitment.response_geometry.tranche_byte_length,
      commitment.response_geometry.max_tranche_count,
    ]),
    commitment.tranche_descriptors.map((d) =>
      plutusConstr(0, [
        d.tranche_index,
        d.start_offset,
        d.byte_length,
        d.chunk_count,
        hexBytes(d.chunk_commitment),
        hexBytes(d.terminal_accumulator),
      ]),
    ),
  ]);

export const encodeCommitteeCommitmentCbor = (
  commitment: DaAvailabilityCommitmentData,
): Buffer => serialisePlutusData(commitmentToPlutusData(commitment));

/** Untagged blake2b-256 of canonical `CommitmentV1` Plutus Data bytes (`commitment_hash_v1`). */
export const committeeCommitmentHashFromCbor = (
  commitmentCbor: Uint8Array,
): Buffer => Buffer.from(blake2b(commitmentCbor, { dkLen: 32 }));

/** Untagged blake2b-256 of canonical `CommitmentV1` Plutus Data (`commitment_hash_v1`). */
export const committeeCommitmentHash = (
  commitment: DaAvailabilityCommitmentData,
): Buffer =>
  committeeCommitmentHashFromCbor(encodeCommitteeCommitmentCbor(commitment));

/** Domain-tagged blake2b-256 message signed by Ed25519 committee members from canonical CBOR. */
export const committeeAttestationMessageFromCbor = (
  commitmentCbor: Buffer,
  blockTimeMs: bigint,
): Buffer =>
  hashDomain(
    ATTESTATION_DOMAIN,
    Buffer.concat([commitmentCbor, encodeCborUnsigned(blockTimeMs)]),
  );

/** Domain-tagged blake2b-256 message signed by Ed25519 committee members (`attestation_message_v1`). */
export const committeeAttestationMessage = (
  commitment: DaAvailabilityCommitmentData,
  blockTimeMs: bigint,
): Buffer =>
  committeeAttestationMessageFromCbor(
    encodeCommitteeCommitmentCbor(commitment),
    blockTimeMs,
  );

/** Terminal commitment hash for a `Published` availability challenge (`published_terminal_commitment_v1`). */
export const committeePublishedTerminalCommitment = (
  commitment: DaAvailabilityCommitmentData,
): Buffer =>
  hashDomain(
    PUBLISHED_TERMINAL_DOMAIN,
    encodeCommitteeCommitmentCbor(commitment),
  );

/** Verify that candidate `payload` binds to `daCommitment` (and `Published.terminalCommitment` if set). */
export const verifyCommitteePayloadBinding = (input: {
  readonly deploymentIdentity: string;
  readonly responseGeometry: DaResponseGeometry;
  readonly headerHash: string;
  readonly daCommitment: Uint8Array;
  readonly challengeStatus?: DaChallengeStatus | null;
  readonly payload: Uint8Array;
}): boolean => {
  if (input.daCommitment.length !== 32) return false;
  let built: DaCommitmentV1Build;
  try {
    built = buildCommitment(input);
  } catch {
    return false;
  }
  if (!built.hash.equals(Buffer.from(input.daCommitment))) return false;
  if (input.challengeStatus?.kind === "Published") {
    const expectedTerminal =
      input.challengeStatus.terminalCommitment.toLowerCase();
    if (!HASH_32.test(expectedTerminal)) return false;
    const actualTerminal = hashDomain(PUBLISHED_TERMINAL_DOMAIN, built.cbor);
    if (!actualTerminal.equals(hexBytes(expectedTerminal))) return false;
  }
  return true;
};

type RejectedCommitteeWitness = {
  readonly index: number;
  readonly reason: string;
};

/**
 * Verify Ed25519 committee signature witnesses against `committeeVkeysHex` over
 * `attestation_message_v1(commitment, blockTimeMs)` and pack valid unique witnesses in
 * strictly ascending `signer_index` order (65 bytes each).
 */
export const verifyAndPackCommitteeWitnesses = async (input: {
  readonly commitment: DaAvailabilityCommitmentData;
  readonly commitmentCbor?: Buffer;
  readonly blockTimeMs: bigint;
  readonly committeeVkeysHex: string;
  readonly witnesses: readonly Buffer[];
}): Promise<{
  readonly packedWitnesses: Buffer;
  readonly validCount: number;
  readonly rejected: readonly RejectedCommitteeWitness[];
}> => {
  await ledgerEd25519SignatureReady();
  const committeeBuf = hexBytes(input.committeeVkeysHex);
  if (committeeBuf.length === 0 || committeeBuf.length % 32 !== 0) {
    throw new DaError(
      "config",
      "Committee verification keys must be a non-empty multiple of 32 bytes",
    );
  }
  const committeeSize = committeeBuf.length / 32;
  const message = committeeAttestationMessageFromCbor(
    input.commitmentCbor ?? encodeCommitteeCommitmentCbor(input.commitment),
    input.blockTimeMs,
  );
  const acceptedByIndex = new Map<number, Buffer>();
  const rejected: RejectedCommitteeWitness[] = [];

  for (let index = 0; index < input.witnesses.length; index++) {
    const witness = input.witnesses[index]!;
    if (witness.length !== 65) {
      rejected.push({
        index,
        reason: `invalid witness length (${witness.length.toString()} bytes, expected 65)`,
      });
      continue;
    }
    const signerIndex = witness[0]!;
    if (signerIndex >= committeeSize) {
      rejected.push({
        index,
        reason: `signer index ${signerIndex.toString()} out of committee range [0, ${committeeSize.toString()})`,
      });
      continue;
    }
    if (acceptedByIndex.has(signerIndex)) {
      rejected.push({
        index,
        reason: `duplicate signer index ${signerIndex.toString()}`,
      });
      continue;
    }
    const sig = witness.subarray(1, 65);
    const vkey = committeeBuf.subarray(
      signerIndex * 32,
      (signerIndex + 1) * 32,
    );
    if (verifyLedgerEd25519Signature(vkey, message, sig)) {
      acceptedByIndex.set(signerIndex, Buffer.from(witness));
    } else {
      rejected.push({
        index,
        reason: `invalid Ed25519 signature for signer index ${signerIndex.toString()}`,
      });
    }
  }

  const sortedIndexes = [...acceptedByIndex.keys()].sort((a, b) => a - b);
  return {
    packedWitnesses: Buffer.concat(
      sortedIndexes.map((idx) => acceptedByIndex.get(idx)!),
    ),
    validCount: sortedIndexes.length,
    rejected,
  };
};

/** Encode `DaVerifierRedeemer { header_hash, da_commitment, proof: CommitteeDaProof }` as CBOR hex. */
export const encodeCommitteeDaVerifierRedeemerHex = (input: {
  readonly headerHash: string;
  readonly daCommitment: Uint8Array;
  readonly availabilityCommitment: DaAvailabilityCommitmentData;
  readonly daParamsRefInputIndex: number;
  readonly poolRefInputIndex: number;
  readonly packedSignatures: Uint8Array;
}): string =>
  serialisePlutusData(
    plutusConstr(0, [
      hexBytes(input.headerHash.toLowerCase()),
      Buffer.from(input.daCommitment),
      plutusConstr(0, [
        commitmentToPlutusData(input.availabilityCommitment),
        BigInt(input.daParamsRefInputIndex),
        BigInt(input.poolRefInputIndex),
        Buffer.from(input.packedSignatures),
      ]),
    ]),
  ).toString("hex");
