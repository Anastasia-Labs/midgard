import { midgardBlake2b256 } from "./codec/blake2b.js";
import {
  DA_COMMITMENT_V1_VERSION,
  DaCommitmentCborWriter,
  daCommitmentV1ChunkLeafHash,
  daCommitmentV1TrancheStartAccumulator,
  daCommitmentV1TrancheStepAccumulator,
} from "./da-commitment.hashes.js";
import {
  buildMidgardValidationMerkleFrontier,
  commitMidgardValidationMerkleFrontier,
} from "./validation-merkle.js";

export type DaCommitmentV1Geometry = {
  readonly chunkByteLength: number;
  readonly trancheByteLength: number;
  readonly maxTrancheCount: number;
};

export type DaCommitmentV1TrancheDescriptor = {
  readonly tranche_index: bigint;
  readonly start_offset: bigint;
  readonly byte_length: bigint;
  readonly chunk_count: bigint;
  readonly chunk_commitment: string;
  readonly terminal_accumulator: string;
};

/** `CommitmentV1` with the field names, integers and hex strings of its Plutus Data schema. */
export type DaCommitmentV1 = {
  readonly version: bigint;
  readonly deployment_identity: string;
  readonly header_hash: string;
  readonly payload_byte_length: bigint;
  readonly response_geometry: {
    readonly chunk_byte_length: bigint;
    readonly tranche_byte_length: bigint;
    readonly max_tranche_count: bigint;
  };
  readonly tranche_descriptors: DaCommitmentV1TrancheDescriptor[];
};

export type DaCommitmentV1Build = {
  readonly commitment: DaCommitmentV1;
  /** Canonical Plutus Data CBOR of `commitment`. */
  readonly cbor: Buffer;
  /** `commitment_hash_v1`: the untagged Blake2b-256 of `cbor`. */
  readonly hash: Buffer;
};

/** An input `CommitmentV1` refuses. */
export class DaCommitmentV1Error extends Error {
  constructor(message: string) {
    super(message);
    this.name = "DaCommitmentV1Error";
  }
}

/** Longest CBOR of the commitment without its descriptors, and of one descriptor. */
const COMMITMENT_FIXED_MAX_BYTES = 91;
const DESCRIPTOR_MAX_BYTES = 92;

const HASH_28_HEX = /^[0-9a-f]{56}$/u;

const hash28 = (hex: string, field: string): Buffer => {
  if (!HASH_28_HEX.test(hex)) {
    throw new DaCommitmentV1Error(`${field} must be 28 lowercase hex bytes`);
  }
  return Buffer.from(hex, "hex");
};

const positive = (value: number, field: string): number => {
  if (!Number.isSafeInteger(value) || value <= 0) {
    throw new DaCommitmentV1Error(`${field} must be a positive safe integer`);
  }
  return value;
};

/** Total length of `blobs`; refuses an empty list or an empty blob. */
const payloadByteLength = (blobs: readonly Uint8Array[]): number => {
  if (blobs.length === 0) {
    throw new DaCommitmentV1Error("a commitment covers at least one blob");
  }
  let total = 0;
  for (const [index, blob] of blobs.entries()) {
    if (blob.length === 0) {
      throw new DaCommitmentV1Error(`blob ${index.toString()} is empty`);
    }
    total += blob.length;
  }
  return total;
};

/**
 * Reads the bytes that `blobs` concatenate, front to back, as views of the
 * blobs themselves: the concatenation is never built.
 */
class BlobCursor {
  private blob = 0;
  private offset = 0;

  constructor(private readonly blobs: readonly Uint8Array[]) {}

  /** Views of the next `length` bytes, one per blob they span. */
  take(length: number): Uint8Array[] {
    const parts: Uint8Array[] = [];
    for (let left = length; left > 0; ) {
      const blob = this.blobs[this.blob]!;
      const end = Math.min(blob.length, this.offset + left);
      parts.push(blob.subarray(this.offset, end));
      left -= end - this.offset;
      this.offset = end;
      if (end === blob.length) {
        this.blob += 1;
        this.offset = 0;
      }
    }
    return parts;
  }
}

type Tranche = {
  readonly trancheIndex: number;
  readonly startOffset: number;
  readonly byteLength: number;
};

/**
 * Calls `visit` with each chunk of `tranche` and its Blake2b-256, in order.
 * `cursor` stands at the tranche's first byte. A chunk that spans blobs is
 * hashed from its parts.
 */
const eachChunk = (
  cursor: BlobCursor,
  tranche: Tranche,
  chunkByteLength: number,
  visit: (chunkOffset: number, length: number, chunkHash: Buffer) => void,
): void => {
  const end = tranche.startOffset + tranche.byteLength;
  for (
    let chunkOffset = tranche.startOffset;
    chunkOffset < end;
    chunkOffset += chunkByteLength
  ) {
    const length = Math.min(chunkByteLength, end - chunkOffset);
    visit(chunkOffset, length, midgardBlake2b256(cursor.take(length)));
  }
};

/**
 * Leaf hashes of the chunks of one tranche of the payload that `blobs`
 * concatenate, `startOffset` counted from the payload's first byte.
 */
export const daCommitmentV1TrancheChunkLeaves = (input: {
  readonly blobs: readonly Uint8Array[];
  readonly trancheIndex: number;
  readonly startOffset: number;
  readonly byteLength: number;
  readonly chunkByteLength: number;
}): Buffer[] => {
  const chunkByteLength = positive(input.chunkByteLength, "chunkByteLength");
  positive(input.byteLength, "byteLength");
  if (input.startOffset + input.byteLength > payloadByteLength(input.blobs)) {
    throw new DaCommitmentV1Error("the tranche ends past the payload");
  }
  const cursor = new BlobCursor(input.blobs);
  cursor.take(input.startOffset);
  const leaves: Buffer[] = [];
  eachChunk(cursor, input, chunkByteLength, (chunkOffset, length, chunkHash) =>
    leaves.push(
      daCommitmentV1ChunkLeafHash({
        trancheIndex: input.trancheIndex,
        chunkIndex: leaves.length,
        chunkOffset,
        chunkByteLength: length,
        chunkHash,
      }),
    ),
  );
  return leaves;
};

type Descriptor = {
  readonly tranche: Tranche;
  readonly chunkCount: number;
  readonly chunkCommitment: Buffer;
  readonly terminalAccumulator: Buffer;
};

const encodeCommitment = (
  deploymentIdentity: Buffer,
  headerHash: Buffer,
  byteLength: number,
  geometry: DaCommitmentV1Geometry,
  descriptors: readonly Descriptor[],
): Buffer => {
  const cbor = new DaCommitmentCborWriter(
    Buffer.alloc(
      COMMITMENT_FIXED_MAX_BYTES + descriptors.length * DESCRIPTOR_MAX_BYTES,
    ),
  )
    .constr0()
    .uint(DA_COMMITMENT_V1_VERSION)
    .bytes(deploymentIdentity)
    .bytes(headerHash)
    .uint(byteLength)
    .constr0()
    .uint(geometry.chunkByteLength)
    .uint(geometry.trancheByteLength)
    .uint(geometry.maxTrancheCount)
    .end()
    .list();
  for (const descriptor of descriptors) {
    cbor
      .constr0()
      .uint(descriptor.tranche.trancheIndex)
      .uint(descriptor.tranche.startOffset)
      .uint(descriptor.tranche.byteLength)
      .uint(descriptor.chunkCount)
      .bytes(descriptor.chunkCommitment)
      .bytes(descriptor.terminalAccumulator)
      .end();
  }
  return Buffer.from(cbor.end().end().written());
};

/**
 * `CommitmentV1` of the payload that `blobs` concatenate in order, with its
 * canonical CBOR and `commitment_hash_v1`. The blobs are never concatenated:
 * a chunk or a tranche that spans blobs is hashed from views of each.
 *
 * Pure and synchronous, and its input and output survive a structured clone,
 * so it can run on a worker thread. Digests are the same before and after
 * `midgardBlake2bReady` resolves; a worker awaits it to hash at full speed.
 */
export const buildDaCommitmentV1 = (input: {
  readonly deploymentIdentity: string;
  readonly headerHash: string;
  readonly blobs: readonly Uint8Array[];
  readonly geometry: DaCommitmentV1Geometry;
}): DaCommitmentV1Build => {
  const deploymentIdentity = hash28(
    input.deploymentIdentity,
    "deploymentIdentity",
  );
  const headerHash = hash28(input.headerHash, "headerHash");
  const geometry: DaCommitmentV1Geometry = {
    chunkByteLength: positive(
      input.geometry.chunkByteLength,
      "chunkByteLength",
    ),
    trancheByteLength: positive(
      input.geometry.trancheByteLength,
      "trancheByteLength",
    ),
    maxTrancheCount: positive(
      input.geometry.maxTrancheCount,
      "maxTrancheCount",
    ),
  };
  const length = payloadByteLength(input.blobs);
  if (length > geometry.trancheByteLength * geometry.maxTrancheCount) {
    throw new DaCommitmentV1Error(
      "the payload exceeds the geometry's tranche capacity",
    );
  }

  const cursor = new BlobCursor(input.blobs);
  const descriptors: Descriptor[] = [];
  for (
    let trancheIndex = 0, startOffset = 0;
    startOffset < length;
    trancheIndex += 1, startOffset += geometry.trancheByteLength
  ) {
    const tranche: Tranche = {
      trancheIndex,
      startOffset,
      byteLength: Math.min(geometry.trancheByteLength, length - startOffset),
    };
    const leaves: Buffer[] = [];
    let accumulator = daCommitmentV1TrancheStartAccumulator({
      deploymentIdentity,
      headerHash,
      ...tranche,
    });
    eachChunk(
      cursor,
      tranche,
      geometry.chunkByteLength,
      (chunkOffset, chunkByteLength, chunkHash) => {
        leaves.push(
          daCommitmentV1ChunkLeafHash({
            trancheIndex,
            chunkIndex: leaves.length,
            chunkOffset,
            chunkByteLength,
            chunkHash,
          }),
        );
        accumulator = daCommitmentV1TrancheStepAccumulator({
          deploymentIdentity,
          headerHash,
          trancheIndex,
          chunkOffset,
          chunkByteLength,
          chunkHash,
          previousAccumulator: accumulator,
        });
      },
    );
    descriptors.push({
      tranche,
      chunkCount: leaves.length,
      chunkCommitment: commitMidgardValidationMerkleFrontier(
        buildMidgardValidationMerkleFrontier(leaves),
      ),
      terminalAccumulator: accumulator,
    });
  }

  const commitment: DaCommitmentV1 = {
    version: BigInt(DA_COMMITMENT_V1_VERSION),
    deployment_identity: input.deploymentIdentity,
    header_hash: input.headerHash,
    payload_byte_length: BigInt(length),
    response_geometry: {
      chunk_byte_length: BigInt(geometry.chunkByteLength),
      tranche_byte_length: BigInt(geometry.trancheByteLength),
      max_tranche_count: BigInt(geometry.maxTrancheCount),
    },
    tranche_descriptors: descriptors.map((descriptor) => ({
      tranche_index: BigInt(descriptor.tranche.trancheIndex),
      start_offset: BigInt(descriptor.tranche.startOffset),
      byte_length: BigInt(descriptor.tranche.byteLength),
      chunk_count: BigInt(descriptor.chunkCount),
      chunk_commitment: descriptor.chunkCommitment.toString("hex"),
      terminal_accumulator: descriptor.terminalAccumulator.toString("hex"),
    })),
  };
  const cbor = encodeCommitment(
    deploymentIdentity,
    headerHash,
    length,
    geometry,
    descriptors,
  );
  return { commitment, cbor, hash: midgardBlake2b256([cbor]) };
};
