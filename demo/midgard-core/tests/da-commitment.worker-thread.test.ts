import { isMainThread } from "node:worker_threads";

import { expect, it } from "vitest";

import { midgardBlake2bReady } from "../src/codec/blake2b.js";
import { buildDaCommitmentV1 } from "../src/da-commitment.build.js";
import {
  cutAt,
  pinGeometry,
  pinPayload,
  PINS,
  PRODUCTION,
} from "./da-commitment.fixtures.js";

// Routed to the threads pool by vitest.config.ts: the builder loads and runs
// on a worker thread, with its input and output passed as a message would
// pass them.
it("builds on a worker thread from cloned input, and its output clones", async () => {
  expect(isMainThread).toBe(false);
  await midgardBlake2bReady;
  const pin = PINS.cases.find(
    (each) => each.geometry === "production" && each.label === "tranche + 1",
  )!;
  const input = structuredClone({
    deploymentIdentity: PINS.deploymentIdentity,
    headerHash: PINS.headerHash,
    blobs: cutAt(pinPayload(pin), [PRODUCTION.chunkByteLength + 1]),
    geometry: pinGeometry(pin),
  });
  const output = structuredClone(buildDaCommitmentV1(input));
  expect(Buffer.from(output.hash).toString("hex")).toBe(pin.hash);
  expect(Buffer.from(output.cbor).toString("hex")).toBe(pin.cbor);
  expect(output.commitment.tranche_descriptors).toHaveLength(2);
});
