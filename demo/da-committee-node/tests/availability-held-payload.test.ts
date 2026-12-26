import { randomBytes } from "node:crypto";
import { rm, writeFile } from "node:fs/promises";

import { daBlobId, type DaEntry } from "@al-ft/midgard-core/da-blob";
import { buildDaCommitmentV1 } from "@al-ft/midgard-core/da-commitment";
import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import * as SDK from "@al-ft/midgard-sdk/da";
import { beforeAll, describe, expect, it } from "vitest";

import { heldAvailabilityPayload } from "../src/availability/held-payload.js";
import { cutBlobs } from "./helpers.da-blocks.js";
import {
  BACKFILL,
  blobRoot,
  openHeldBlocks,
  openHeldBlocksDatabase,
  PRUNE_BOUNDARY,
  storePath,
  writePending,
} from "./helpers/held-blocks.js";

const DEPLOYMENT_IDENTITY = "11".repeat(28);
const GEOMETRY = {
  chunkByteLength: 4_096,
  trancheByteLength: 4 * 1024 * 1024,
  maxTrancheCount: 16,
};

let url: string;

beforeAll(async () => {
  url = await openHeldBlocksDatabase();
});

/** `count` withdrawal entries of random bytes. */
const entries = (count: number): DaEntry[] =>
  Array.from({ length: count }, () => ({
    kind: "withdrawal",
    key: randomBytes(32),
    value: randomBytes(600),
  }));

/** The commitment of `blobs` under `headerHash`, as the sequencer builds it. */
const commitmentOf = (headerHash: string, blobs: readonly Buffer[]) =>
  buildDaCommitmentV1({
    deploymentIdentity: DEPLOYMENT_IDENTITY,
    headerHash,
    blobs,
    geometry: GEOMETRY,
  });

/**
 * A member holding, under a fresh header hash, the block `blobs` make, by
 * backfill. Returns the challenge's commitment of the same blobs.
 */
const holding = async (blobs: readonly Buffer[]) => {
  const root = await blobRoot();
  const store = new DaBlobStore(root);
  const held = openHeldBlocks(url, store);
  const headerHash = randomBytes(28);
  const built = commitmentOf(headerHash.toString("hex"), blobs);
  const tested = blobs.map((bytes) => ({ id: daBlobId(bytes), bytes }));
  await writePending(store, tested);
  await expect(
    held.hold(
      {
        headerHash,
        header: randomBytes(48),
        commitment: built.cbor,
        blockSlot: PRUNE_BOUNDARY + 1n,
        blobs: tested.map(({ id, bytes }) => ({
          blobId: id,
          byteLength: bytes.length,
        })),
      },
      BACKFILL,
    ),
  ).resolves.toMatchObject({ kind: "held" });
  const payloadOf = (commitment: SDK.DaAvailabilityCommitment) =>
    heldAvailabilityPayload({
      held,
      blobs: store,
      deploymentIdentity: DEPLOYMENT_IDENTITY,
      commitment,
    });
  return { root, tested, headerHash, commitment: built.commitment, payloadOf };
};

describe("the availability payload of a held block", () => {
  it.each([
    ["one blob", 1],
    ["several blobs", 4],
  ])(
    "is the bytes of a block of %s, which the challenge's commitment accepts",
    async (_, blobCount) => {
      const blobs = await cutBlobs(entries(blobCount * 3), 3);
      expect(blobs).toHaveLength(blobCount);
      const { commitment, payloadOf } = await holding(blobs);

      const payload = await payloadOf(commitment);

      expect(payload).toBeDefined();
      expect(
        SDK.verifyDaAvailabilityPayloadCommitment({
          commitment,
          payload: payload!,
        }),
      ).toBe(true);
    },
  );

  it("is undefined for a header the member holds no block for", async () => {
    const blobs = await cutBlobs(entries(3), 3);
    const { payloadOf } = await holding(blobs);
    const other = commitmentOf(randomBytes(28).toString("hex"), blobs);

    await expect(payloadOf(other.commitment)).resolves.toBeUndefined();
  });

  it("throws, naming the header and the blob, when a held blob's file is missing", async () => {
    const blobs = await cutBlobs(entries(6), 3);
    const { root, tested, headerHash, commitment, payloadOf } =
      await holding(blobs);
    await rm(storePath(root, tested[1]!.id));

    await expect(payloadOf(commitment)).rejects.toThrow(
      new RegExp(
        `${headerHash.toString("hex")}.*${tested[1]!.id.toString("hex")}`,
      ),
    );
  });

  it("throws, naming the header and the blob, when a held blob's file holds other bytes", async () => {
    const blobs = await cutBlobs(entries(6), 3);
    const { root, tested, headerHash, commitment, payloadOf } =
      await holding(blobs);
    const altered = Buffer.from(tested[0]!.bytes);
    altered[altered.length - 1] ^= 0xff;
    await writeFile(storePath(root, tested[0]!.id), altered);

    await expect(payloadOf(commitment)).rejects.toThrow(
      new RegExp(
        `${headerHash.toString("hex")}.*${tested[0]!.id.toString("hex")}`,
      ),
    );
  });

  it("throws when the held block is not the one the challenge commits to", async () => {
    const { headerHash, payloadOf } = await holding(
      await cutBlobs(entries(3), 3),
    );
    const challenged = commitmentOf(
      headerHash.toString("hex"),
      await cutBlobs(entries(3), 3),
    );

    await expect(payloadOf(challenged.commitment)).rejects.toThrow(
      new RegExp(
        `${headerHash.toString("hex")} does not match the challenged commitment`,
      ),
    );
  });
});
