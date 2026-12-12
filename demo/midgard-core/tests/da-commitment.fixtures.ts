import { readFileSync } from "node:fs";

import {
  buildDaCommitmentV1,
  type DaCommitmentV1Geometry,
} from "../src/da-commitment.build.js";
import { prng, randomBytes } from "./da-blob.fixtures.js";

type Pin = {
  readonly geometry: string;
  readonly label: string;
  readonly length: number;
  readonly seed: number;
  /** `commitment_hash_v1`, hex. */
  readonly hash: string;
  /** The commitment's whole CBOR, hex, for commitments of at most three tranches. */
  readonly cbor?: string;
};

/**
 * `CommitmentV1` hashes, and CBOR where it is short, of seeded payloads in
 * the geometries the deployments and tests use: production, and those of
 * the SDK, `midgard-fault-proofs` and golden-vector tests. A case's payload
 * is {@link pinPayload}.
 */
export const PINS = JSON.parse(
  readFileSync(
    new URL("./fixtures/da-commitment-v1.pins.json", import.meta.url),
    "utf8",
  ),
) as {
  readonly deploymentIdentity: string;
  readonly headerHash: string;
  readonly geometries: Readonly<Record<string, DaCommitmentV1Geometry>>;
  readonly cases: readonly Pin[];
};

export const PRODUCTION = PINS.geometries["production"]!;

export const pinPayload = (pin: Pin): Buffer =>
  randomBytes(prng(pin.seed), pin.length);

export const pinGeometry = (pin: Pin): DaCommitmentV1Geometry =>
  PINS.geometries[pin.geometry]!;

export const buildPinned = (
  blobs: readonly Uint8Array[],
  geometry: DaCommitmentV1Geometry = PRODUCTION,
  ids: {
    readonly deploymentIdentity?: string;
    readonly headerHash?: string;
  } = {},
) =>
  buildDaCommitmentV1({
    deploymentIdentity: PINS.deploymentIdentity,
    headerHash: PINS.headerHash,
    ...ids,
    blobs,
    geometry,
  });

/** `payload` as views cut at each of the ascending positions `cuts`. */
export const cutAt = (
  payload: Buffer,
  cuts: readonly number[],
): readonly Buffer[] => {
  const starts = [0, ...cuts];
  return starts.map((start, index) =>
    payload.subarray(start, starts[index + 1] ?? payload.length),
  );
};
