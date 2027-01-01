import { beforeAll, describe, expect, it } from "vitest";

import { midgardBlake2bReady } from "../src/codec/blake2b.js";
import { encodeDaBlob } from "../src/da-blob.blob.js";
import { concatDaBlobs } from "../src/da-blob.block-bytes.js";
import { encodeDaEntryList } from "../src/da-blob.entries.js";
import {
  type DaCommitmentV1Build,
  DaCommitmentV1Error,
  type DaCommitmentV1Geometry,
  daCommitmentV1TrancheChunkLeaves,
} from "../src/da-commitment.build.js";
import {
  buildMidgardValidationMerkleFrontier,
  commitMidgardValidationMerkleFrontier,
} from "../src/validation-merkle.js";
import { prng, randomBytes, randomEntry } from "./da-blob.fixtures.js";
import {
  buildPinned,
  cutAt,
  pinGeometry,
  pinPayload,
  PINS,
  PRODUCTION,
} from "./da-commitment.fixtures.js";

/** A 64 MiB case generates and hashes a whole block; give a busy machine room. */
const BLOCK_TIMEOUT_MS = 60_000;

const expectSameBuild = (
  actual: DaCommitmentV1Build,
  expected: DaCommitmentV1Build,
): void => {
  expect(actual.commitment).toEqual(expected.commitment);
  expect(actual.cbor.equals(expected.cbor)).toBe(true);
  expect(actual.hash.equals(expected.hash)).toBe(true);
};

// Digests are the same either way; libsodium only makes them fast.
beforeAll(async () => {
  await midgardBlake2bReady;
});

describe("CommitmentV1 pinned vectors", () => {
  it.each(
    PINS.cases.map((pin) => [
      `${pin.geometry}, ${pin.label} (${pin.length.toString()} bytes)`,
      pin,
    ]),
  )(
    "%s",
    (_name, pin) => {
      const built = buildPinned([pinPayload(pin)], pinGeometry(pin));
      expect(built.hash.toString("hex")).toBe(pin.hash);
      if (pin.cbor !== undefined) {
        expect(built.cbor.toString("hex")).toBe(pin.cbor);
      }
    },
    BLOCK_TIMEOUT_MS,
  );
});

describe("where the blobs are cut does not change the commitment", () => {
  const { chunkByteLength: chunk, trancheByteLength: tranche } = PRODUCTION;
  const payload = randomBytes(prng(0x5917), tranche + 3 * chunk + 7);
  const whole = buildPinned([payload]);

  it.each([
    chunk - 1,
    chunk,
    chunk + 1,
    tranche - 1,
    tranche,
    tranche + 1,
    tranche + chunk,
  ])("one cut at byte %i", (position) => {
    expectSameBuild(buildPinned(cutAt(payload, [position])), whole);
  });

  it("seeded cuts, and every boundary cut at once", () => {
    const next = prng(0xc475);
    for (let round = 0; round < 8; round += 1) {
      const cuts = new Set<number>();
      const count = 1 + (next() % 24);
      while (cuts.size < count) cuts.add(1 + (next() % (payload.length - 1)));
      const sorted = [...cuts].sort((a, b) => a - b);
      expectSameBuild(buildPinned(cutAt(payload, sorted)), whole);
    }
    const boundaries = [chunk - 1, chunk, chunk + 1, tranche - 1, tranche];
    expectSameBuild(
      buildPinned(cutAt(payload, [...boundaries, tranche + 1])),
      whole,
    );
  });

  it("one-byte blobs, chunks spanning thousands of them", () => {
    const bytes = payload.subarray(0, 2 * chunk + 3);
    const blobs = Array.from(bytes, (_byte, index) =>
      bytes.subarray(index, index + 1),
    );
    expectSameBuild(buildPinned(blobs), buildPinned([bytes]));
  });

  it("one-byte blobs across a tranche boundary", () => {
    const geometry = PINS.geometries["chunk-3"]!;
    const bytes = payload.subarray(0, geometry.trancheByteLength + 5);
    const blobs = Array.from(bytes, (_byte, index) =>
      bytes.subarray(index, index + 1),
    );
    expectSameBuild(
      buildPinned(blobs, geometry),
      buildPinned([bytes], geometry),
    );
  });

  it("each tranche's leaves over cut blobs commit to its descriptor", () => {
    const blobs = cutAt(payload, [chunk + 1, tranche - 1, tranche + 2]);
    for (const descriptor of whole.commitment.tranche_descriptors) {
      const leaves = daCommitmentV1TrancheChunkLeaves({
        blobs,
        trancheIndex: Number(descriptor.tranche_index),
        startOffset: Number(descriptor.start_offset),
        byteLength: Number(descriptor.byte_length),
        chunkByteLength: chunk,
      });
      expect(BigInt(leaves.length)).toBe(descriptor.chunk_count);
      expect(
        commitMidgardValidationMerkleFrontier(
          buildMidgardValidationMerkleFrontier(leaves),
        ).toString("hex"),
      ).toBe(descriptor.chunk_commitment);
    }
  });
});

it("a block's blobs commit as their concatenation", async () => {
  const next = prng(0xb10b);
  const blobs = await Promise.all(
    Array.from({ length: 8 }, () =>
      encodeDaBlob(
        encodeDaEntryList(
          Array.from({ length: 1 + (next() % 24) }, () =>
            randomEntry(next, 8_192),
          ),
        ),
      ),
    ),
  );
  const block = concatDaBlobs(blobs);
  for (const geometry of [PRODUCTION, PINS.geometries["chunk-4095"]!]) {
    expectSameBuild(
      buildPinned(blobs, geometry),
      buildPinned([block], geometry),
    );
  }
});

describe("refusals", () => {
  const tiny = { chunkByteLength: 2, trancheByteLength: 4, maxTrancheCount: 2 };
  const build = (
    blobs: readonly Uint8Array[],
    change: Partial<DaCommitmentV1Geometry> = {},
    ids: Parameters<typeof buildPinned>[2] = {},
  ) => buildPinned(blobs, { ...tiny, ...change }, ids);

  it("accepts a payload that fills the geometry's capacity", () => {
    expect(
      build([Buffer.alloc(8, 1)]).commitment.tranche_descriptors,
    ).toHaveLength(2);
  });

  it.each([
    ["an empty list of blobs", () => build([])],
    ["an empty blob", () => build([Buffer.from([1]), Buffer.alloc(0)])],
    [
      "a byte past the geometry's capacity",
      () => build([Buffer.alloc(8, 1), Buffer.from([1])]),
    ],
    [
      "a zero chunk length",
      () => build([Buffer.from([1])], { chunkByteLength: 0 }),
    ],
    [
      "an uppercase deployment identity",
      () =>
        build(
          [Buffer.from([1])],
          {},
          {
            deploymentIdentity: PINS.deploymentIdentity.toUpperCase(),
          },
        ),
    ],
    [
      "a 27-byte header hash",
      () =>
        build([Buffer.from([1])], {}, { headerHash: PINS.headerHash.slice(2) }),
    ],
  ])("refuses %s", (_name, run) => {
    expect(run).toThrow(DaCommitmentV1Error);
  });
});
