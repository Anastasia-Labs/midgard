import {
  ledgerEd25519SignatureReady,
  verifyLedgerEd25519Signature,
} from "@al-ft/midgard-core/ed25519-ledger-signature";
import {
  buildMidgardValidationMerkleMembershipIndex,
  commitMidgardValidationMerkleFrontier,
} from "@al-ft/midgard-core/validation-merkle";
import { blake2b } from "@noble/hashes/blake2.js";

import { DaError } from "../errors.js";
import type {
  DaAvailabilityCommitmentData,
  DaChallengeStatus,
  DaResponseGeometry,
  DaTrancheDescriptorData,
} from "../types.js";
import { hexBytes, plutusConstr, serialisePlutusData } from "./plutus-data.js";

const COMMITMENT_VERSION = 1n;
const ATTESTATION_DOMAIN = Buffer.from(
  "MidgardDaAvailabilityAttestationV1",
  "ascii",
);
const TRANCHE_START_DOMAIN = Buffer.from(
  "MidgardDaAvailabilityTrancheStartV1",
  "ascii",
);
const TRANCHE_STEP_DOMAIN = Buffer.from(
  "MidgardDaAvailabilityTrancheStepV1",
  "ascii",
);
const PUBLISHED_TERMINAL_DOMAIN = Buffer.from(
  "MidgardDaAvailabilityPublishedV1",
  "ascii",
);
const CHUNK_LEAF_DOMAIN = Buffer.from(
  "MidgardDaAvailabilityChunkLeafV1",
  "ascii",
);

const HASH_28 = /^[0-9a-f]{56}$/u;
const HASH_32 = /^[0-9a-f]{64}$/u;

const hashDomain = (domain: Buffer, dataCbor: Buffer): Buffer =>
  Buffer.from(blake2b(Buffer.concat([domain, dataCbor]), { dkLen: 32 }));

const chunkLeafHash = (input: {
  readonly trancheIndex: number;
  readonly chunkIndex: number;
  readonly chunkOffset: number;
  readonly chunkByteLength: number;
  readonly chunkHash: Buffer;
}): Buffer =>
  hashDomain(
    CHUNK_LEAF_DOMAIN,
    serialisePlutusData(
      plutusConstr(0, [
        COMMITMENT_VERSION,
        BigInt(input.trancheIndex),
        BigInt(input.chunkIndex),
        BigInt(input.chunkOffset),
        BigInt(input.chunkByteLength),
        input.chunkHash,
      ]),
    ),
  );

const trancheStartAccumulator = (input: {
  readonly deploymentIdentity: Buffer;
  readonly headerHash: Buffer;
  readonly trancheIndex: number;
  readonly startOffset: number;
  readonly byteLength: number;
}): Buffer =>
  hashDomain(
    TRANCHE_START_DOMAIN,
    serialisePlutusData(
      plutusConstr(0, [
        COMMITMENT_VERSION,
        input.deploymentIdentity,
        input.headerHash,
        BigInt(input.trancheIndex),
        BigInt(input.startOffset),
        BigInt(input.byteLength),
      ]),
    ),
  );

const trancheStepAccumulator = (input: {
  readonly deploymentIdentity: Buffer;
  readonly headerHash: Buffer;
  readonly trancheIndex: number;
  readonly chunkOffset: number;
  readonly chunkByteLength: number;
  readonly chunkHash: Buffer;
  readonly previousAccumulator: Buffer;
}): Buffer =>
  hashDomain(
    TRANCHE_STEP_DOMAIN,
    serialisePlutusData(
      plutusConstr(0, [
        COMMITMENT_VERSION,
        input.deploymentIdentity,
        input.headerHash,
        BigInt(input.trancheIndex),
        BigInt(input.chunkOffset),
        BigInt(input.chunkByteLength),
        input.chunkHash,
        input.previousAccumulator,
      ]),
    ),
  );

/** Pure Lucid-free builder for canonical `CommitmentV1` matching Aiken & SDK byte-for-byte. */
export const buildCommitteeCommitment = (input: {
  readonly deploymentIdentity: string;
  readonly headerHash: string;
  readonly payload: Uint8Array;
  readonly responseGeometry: DaResponseGeometry;
}): DaAvailabilityCommitmentData => {
  const deploymentId = input.deploymentIdentity.toLowerCase();
  const headerHash = input.headerHash.toLowerCase();
  if (!HASH_28.test(deploymentId) || !HASH_28.test(headerHash)) {
    throw new DaError(
      "invalid_input",
      "deploymentIdentity and headerHash must be 28-byte lowercase hex",
    );
  }
  if (input.payload.length === 0) {
    throw new DaError("invalid_input", "Commitment payload must be non-empty");
  }
  const { chunkByteLength, trancheByteLength, maxTrancheCount } =
    input.responseGeometry;
  if (
    chunkByteLength <= 0 ||
    trancheByteLength <= 0 ||
    maxTrancheCount <= 0 ||
    input.payload.length > trancheByteLength * maxTrancheCount
  ) {
    throw new DaError(
      "invalid_input",
      "Invalid response geometry or payload exceeds max tranche capacity",
    );
  }

  const deploymentBuf = hexBytes(deploymentId);
  const headerBuf = hexBytes(headerHash);
  const descriptors: DaTrancheDescriptorData[] = [];
  let trancheIndex = 0;

  for (
    let startOffset = 0;
    startOffset < input.payload.length;
    startOffset += trancheByteLength
  ) {
    const byteLength = Math.min(
      trancheByteLength,
      input.payload.length - startOffset,
    );
    const endOffset = startOffset + byteLength;
    const leaves: Buffer[] = [];
    let accumulator = trancheStartAccumulator({
      deploymentIdentity: deploymentBuf,
      headerHash: headerBuf,
      trancheIndex,
      startOffset,
      byteLength,
    });
    let chunkIndex = 0;
    for (
      let chunkOffset = startOffset;
      chunkOffset < endOffset;
      chunkOffset += chunkByteLength
    ) {
      const chunkEnd = Math.min(chunkOffset + chunkByteLength, endOffset);
      const chunk = input.payload.subarray(chunkOffset, chunkEnd);
      const chunkHash = Buffer.from(blake2b(chunk, { dkLen: 32 }));
      leaves.push(
        chunkLeafHash({
          trancheIndex,
          chunkIndex,
          chunkOffset,
          chunkByteLength: chunk.length,
          chunkHash,
        }),
      );
      accumulator = trancheStepAccumulator({
        deploymentIdentity: deploymentBuf,
        headerHash: headerBuf,
        trancheIndex,
        chunkOffset,
        chunkByteLength: chunk.length,
        chunkHash,
        previousAccumulator: accumulator,
      });
      chunkIndex += 1;
    }
    const membership = buildMidgardValidationMerkleMembershipIndex(leaves);
    descriptors.push({
      tranche_index: BigInt(trancheIndex),
      start_offset: BigInt(startOffset),
      byte_length: BigInt(byteLength),
      chunk_count: BigInt(leaves.length),
      chunk_commitment: Buffer.from(
        commitMidgardValidationMerkleFrontier(membership.frontier),
      ).toString("hex"),
      terminal_accumulator: accumulator.toString("hex"),
    });
    trancheIndex += 1;
  }

  return {
    version: COMMITMENT_VERSION,
    deployment_identity: deploymentId,
    header_hash: headerHash,
    payload_byte_length: BigInt(input.payload.length),
    response_geometry: {
      chunk_byte_length: BigInt(chunkByteLength),
      tranche_byte_length: BigInt(trancheByteLength),
      max_tranche_count: BigInt(maxTrancheCount),
    },
    tranche_descriptors: descriptors,
  };
};

export const commitmentToPlutusData = (
  commitment: DaAvailabilityCommitmentData,
) =>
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
): Buffer => hashDomain(ATTESTATION_DOMAIN, commitmentCbor);

/** Domain-tagged blake2b-256 message signed by Ed25519 committee members (`attestation_message_v1`). */
export const committeeAttestationMessage = (
  commitment: DaAvailabilityCommitmentData,
): Buffer =>
  committeeAttestationMessageFromCbor(
    encodeCommitteeCommitmentCbor(commitment),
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
  let commitmentCbor: Buffer;
  try {
    commitmentCbor = encodeCommitteeCommitmentCbor(
      buildCommitteeCommitment({
        deploymentIdentity: input.deploymentIdentity,
        headerHash: input.headerHash,
        payload: input.payload,
        responseGeometry: input.responseGeometry,
      }),
    );
  } catch {
    return false;
  }
  const actualHash = committeeCommitmentHashFromCbor(commitmentCbor);
  if (!actualHash.equals(Buffer.from(input.daCommitment))) return false;
  if (input.challengeStatus?.kind === "Published") {
    const expectedTerminal =
      input.challengeStatus.terminalCommitment.toLowerCase();
    if (!HASH_32.test(expectedTerminal)) return false;
    const actualTerminal = hashDomain(
      PUBLISHED_TERMINAL_DOMAIN,
      commitmentCbor,
    );
    if (!actualTerminal.equals(hexBytes(expectedTerminal))) return false;
  }
  return true;
};

export type RejectedCommitteeWitness = {
  readonly index: number;
  readonly reason: string;
};

/**
 * Verify Ed25519 committee signature witnesses against `committeeVkeysHex` over
 * `attestation_message_v1(commitment)` and pack valid unique witnesses in
 * strictly ascending `signer_index` order (65 bytes each).
 */
export const verifyAndPackCommitteeWitnesses = async (input: {
  readonly commitment: DaAvailabilityCommitmentData;
  readonly commitmentCbor?: Buffer;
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
  const message =
    input.commitmentCbor !== undefined
      ? committeeAttestationMessageFromCbor(input.commitmentCbor)
      : committeeAttestationMessage(input.commitment);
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

/** Encode Phase-1 `DaVerifierRedeemer { header_hash, da_commitment, proof: 0 }` as CBOR hex. */
export const encodeCelestiaDaVerifierRedeemerHex = (input: {
  readonly headerHash: string;
  readonly daCommitment: Uint8Array;
}): string =>
  serialisePlutusData(
    plutusConstr(0, [
      hexBytes(input.headerHash.toLowerCase()),
      Buffer.from(input.daCommitment),
      0n,
    ]),
  ).toString("hex");
