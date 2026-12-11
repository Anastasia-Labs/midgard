import { midgardBlake2b256 } from "@al-ft/midgard-core/codec";
import {
  buildDaCommitmentV1,
  daCommitmentV1ChunkLeafHash,
  daCommitmentV1TrancheChunkLeaves,
  daCommitmentV1TrancheStepAccumulator,
} from "@al-ft/midgard-core/da-commitment";
import { Data } from "@lucid-evolution/lucid";

import { assertCanonicalDaAvailabilityResponseGeometry } from "./availability-challenge.assert-canonical-da-availability-parameters.js";
import {
  DaAvailabilityCommitmentError,
  daAvailabilityResponseWindowMs,
  type DaAvailabilityTrancheLayout,
  hashDomainAndData,
  requireHash,
  requireSafePositiveInteger,
} from "./availability-challenge.da-availability-mint-redeemer-schema.js";
import {
  DA_AVAILABILITY_COMMITMENT_VERSION,
  DA_AVAILABILITY_MAX_TRANCHE_COUNT_SAFETY,
  DaAvailabilityCommitment,
  DaAvailabilityResponseGeometry,
  DaAvailabilityTerminalAccumulatorStepSchema,
  DaAvailabilityTrancheTerminalStatus,
  TERMINAL_ACCUMULATOR_STEP_DOMAIN,
} from "./availability-challenge.da-availability-tranche-datum-schema.js";

/** Cross-language twin of the bounded per-tranche terminal fold. */
export const foldDaAvailabilityTerminalAccumulator = (input: {
  readonly previousAccumulator: string;
  readonly trancheIndex: number;
  readonly status: DaAvailabilityTrancheTerminalStatus;
}): string => {
  requireHash(input.previousAccumulator, 32, "previousAccumulator");
  if (
    !Number.isSafeInteger(input.trancheIndex) ||
    input.trancheIndex < 0 ||
    input.trancheIndex >= DA_AVAILABILITY_MAX_TRANCHE_COUNT_SAFETY
  ) {
    throw new DaAvailabilityCommitmentError(
      "terminal accumulator tranche index must be a canonical bounded integer",
    );
  }
  if ("PublishedTranche" in input.status) {
    requireHash(
      input.status.PublishedTranche.terminal_accumulator,
      32,
      "status.PublishedTranche.terminal_accumulator",
    );
  } else {
    const timedOut = input.status.TimedOutTranche;
    if (timedOut.next_offset < 0n) {
      throw new DaAvailabilityCommitmentError(
        "timed-out tranche next offset must be non-negative",
      );
    }
    requireHash(
      timedOut.partial_accumulator,
      32,
      "status.TimedOutTranche.partial_accumulator",
    );
  }
  const cbor = Data.to(
    {
      version: DA_AVAILABILITY_COMMITMENT_VERSION,
      previous_accumulator: input.previousAccumulator,
      tranche_index: BigInt(input.trancheIndex),
      status: input.status,
    } as never,
    DaAvailabilityTerminalAccumulatorStepSchema as never,
  );
  return hashDomainAndData(TERMINAL_ACCUMULATOR_STEP_DOMAIN, cbor);
};

export const daAvailabilityTrancheStepAccumulator = (input: {
  readonly deploymentIdentity: string;
  readonly headerHash: string;
  readonly trancheIndex: number;
  readonly chunkOffset: number;
  readonly chunk: Uint8Array;
  readonly previousAccumulator: string;
}): string => {
  requireHash(input.deploymentIdentity, 28, "deploymentIdentity");
  requireHash(input.headerHash, 28, "headerHash");
  requireHash(input.previousAccumulator, 32, "previousAccumulator");
  requireSafePositiveInteger(input.chunk.length, "chunk.length");
  if (
    !Number.isSafeInteger(input.trancheIndex) ||
    input.trancheIndex < 0 ||
    input.trancheIndex >= DA_AVAILABILITY_MAX_TRANCHE_COUNT_SAFETY ||
    !Number.isSafeInteger(input.chunkOffset) ||
    input.chunkOffset < 0
  ) {
    throw new DaAvailabilityCommitmentError(
      "tranche index and chunk offset must be canonical non-negative integers",
    );
  }
  return daCommitmentV1TrancheStepAccumulator({
    deploymentIdentity: Buffer.from(input.deploymentIdentity, "hex"),
    headerHash: Buffer.from(input.headerHash, "hex"),
    trancheIndex: input.trancheIndex,
    chunkOffset: input.chunkOffset,
    chunkByteLength: input.chunk.length,
    chunkHash: midgardBlake2b256([input.chunk]),
    previousAccumulator: Buffer.from(input.previousAccumulator, "hex"),
  }).toString("hex");
};

export const daAvailabilityChunkLeafHash = (input: {
  readonly trancheIndex: number;
  readonly chunkIndex: number;
  readonly chunkOffset: number;
  readonly chunkByteLength: number;
  readonly chunkHash: string;
}): string => {
  for (const [field, value] of [
    ["trancheIndex", input.trancheIndex],
    ["chunkIndex", input.chunkIndex],
    ["chunkOffset", input.chunkOffset],
  ] as const) {
    if (!Number.isSafeInteger(value) || value < 0) {
      throw new DaAvailabilityCommitmentError(
        `${field} must be a canonical non-negative safe integer`,
      );
    }
  }
  requireSafePositiveInteger(input.chunkByteLength, "chunkByteLength");
  requireHash(input.chunkHash, 32, "chunkHash");
  return daCommitmentV1ChunkLeafHash({
    ...input,
    chunkHash: Buffer.from(input.chunkHash, "hex"),
  }).toString("hex");
};

export const trancheChunkLeafHashes = (input: {
  readonly layout: DaAvailabilityTrancheLayout;
  readonly payload: Uint8Array;
  readonly chunkByteLength: number;
}): readonly Buffer[] =>
  daCommitmentV1TrancheChunkLeaves({
    ...input.layout,
    blobs: [input.payload],
    chunkByteLength: input.chunkByteLength,
  });

export const buildDaAvailabilityCommitment = (input: {
  readonly deploymentIdentity: string;
  readonly headerHash: string;
  readonly payload: Uint8Array;
  readonly responseGeometry: DaAvailabilityResponseGeometry;
}): DaAvailabilityCommitment => {
  requireHash(input.deploymentIdentity, 28, "deploymentIdentity");
  requireHash(input.headerHash, 28, "headerHash");
  assertCanonicalDaAvailabilityResponseGeometry(input.responseGeometry);
  // Refuses an empty payload and one past the 64 MiB class.
  daAvailabilityResponseWindowMs(input.payload.length);
  return buildDaCommitmentV1({
    deploymentIdentity: input.deploymentIdentity,
    headerHash: input.headerHash,
    blobs: [input.payload],
    geometry: {
      chunkByteLength: Number(input.responseGeometry.chunk_byte_length),
      trancheByteLength: Number(input.responseGeometry.tranche_byte_length),
      maxTrancheCount: Number(input.responseGeometry.max_tranche_count),
    },
  }).commitment;
};
