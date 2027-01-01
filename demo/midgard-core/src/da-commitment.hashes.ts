import { midgardBlake2b256 } from "./codec/blake2b.js";

/** `CommitmentV1.version`, and the first field of every preimage it hashes. */
export const DA_COMMITMENT_V1_VERSION = 1;

const TRANCHE_START_DOMAIN = Buffer.from(
  "MidgardDaAvailabilityTrancheStartV1",
  "ascii",
);
const TRANCHE_STEP_DOMAIN = Buffer.from(
  "MidgardDaAvailabilityTrancheStepV1",
  "ascii",
);
const CHUNK_LEAF_DOMAIN = Buffer.from(
  "MidgardDaAvailabilityChunkLeafV1",
  "ascii",
);

/**
 * Writes Plutus Data CBOR as Aiken's `serialise_data` encodes it, for the
 * shapes `CommitmentV1` uses: constructor 0 and lists with indefinite-length
 * item lists, unsigned integers below 2^32 in their shortest head, and byte
 * strings of at most 64 bytes, which Plutus Data writes in one piece. Every
 * write is bounds-checked, so a target too short throws rather than
 * truncating. Writing in place lets the per-chunk preimages reuse one buffer
 * instead of allocating three per chunk.
 */
export class DaCommitmentCborWriter {
  private length = 0;

  constructor(private readonly target: Buffer) {}

  /** Starts over, with `prefix` (a hash domain) before the CBOR. */
  reset(prefix: Uint8Array): this {
    this.target.set(prefix, 0);
    this.length = prefix.length;
    return this;
  }

  constr0(): this {
    return this.byte(0xd8).byte(0x79).byte(0x9f);
  }

  /** A non-empty list; an empty one is `0x80`, which no list here is. */
  list(): this {
    return this.byte(0x9f);
  }

  end(): this {
    return this.byte(0xff);
  }

  uint(value: number): this {
    return this.head(0, value);
  }

  bytes(value: Uint8Array): this {
    this.head(2, value.length);
    this.target.set(value, this.length);
    this.length += value.length;
    return this;
  }

  written(): Buffer {
    return this.target.subarray(0, this.length);
  }

  private byte(value: number): this {
    this.length = this.target.writeUInt8(value, this.length);
    return this;
  }

  private head(major: number, value: number): this {
    const high = major << 5;
    if (value < 24) return this.byte(high | value);
    if (value <= 0xff) return this.byte(high | 24).byte(value);
    if (value <= 0xffff) {
      this.byte(high | 25);
      this.length = this.target.writeUInt16BE(value, this.length);
      return this;
    }
    this.byte(high | 26);
    this.length = this.target.writeUInt32BE(value, this.length);
    return this;
  }
}

/** Room for the longest preimage below, the step's 182 bytes. */
const preimage = new DaCommitmentCborWriter(Buffer.alloc(256));

/** Leaf of chunk `chunkIndex` in its tranche's chunk Merkle tree. */
export const daCommitmentV1ChunkLeafHash = (chunk: {
  readonly trancheIndex: number;
  readonly chunkIndex: number;
  readonly chunkOffset: number;
  readonly chunkByteLength: number;
  readonly chunkHash: Uint8Array;
}): Buffer =>
  midgardBlake2b256([
    preimage
      .reset(CHUNK_LEAF_DOMAIN)
      .constr0()
      .uint(DA_COMMITMENT_V1_VERSION)
      .uint(chunk.trancheIndex)
      .uint(chunk.chunkIndex)
      .uint(chunk.chunkOffset)
      .uint(chunk.chunkByteLength)
      .bytes(chunk.chunkHash)
      .end()
      .written(),
  ]);

/** A tranche's accumulator before its first chunk. */
export const daCommitmentV1TrancheStartAccumulator = (tranche: {
  readonly deploymentIdentity: Uint8Array;
  readonly headerHash: Uint8Array;
  readonly trancheIndex: number;
  readonly startOffset: number;
  readonly byteLength: number;
}): Buffer =>
  midgardBlake2b256([
    preimage
      .reset(TRANCHE_START_DOMAIN)
      .constr0()
      .uint(DA_COMMITMENT_V1_VERSION)
      .bytes(tranche.deploymentIdentity)
      .bytes(tranche.headerHash)
      .uint(tranche.trancheIndex)
      .uint(tranche.startOffset)
      .uint(tranche.byteLength)
      .end()
      .written(),
  ]);

/** A tranche's accumulator after the chunk at `chunkOffset`. */
export const daCommitmentV1TrancheStepAccumulator = (step: {
  readonly deploymentIdentity: Uint8Array;
  readonly headerHash: Uint8Array;
  readonly trancheIndex: number;
  readonly chunkOffset: number;
  readonly chunkByteLength: number;
  readonly chunkHash: Uint8Array;
  readonly previousAccumulator: Uint8Array;
}): Buffer =>
  midgardBlake2b256([
    preimage
      .reset(TRANCHE_STEP_DOMAIN)
      .constr0()
      .uint(DA_COMMITMENT_V1_VERSION)
      .bytes(step.deploymentIdentity)
      .bytes(step.headerHash)
      .uint(step.trancheIndex)
      .uint(step.chunkOffset)
      .uint(step.chunkByteLength)
      .bytes(step.chunkHash)
      .bytes(step.previousAccumulator)
      .end()
      .written(),
  ]);
