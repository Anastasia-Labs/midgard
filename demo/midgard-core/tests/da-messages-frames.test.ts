import { describe, expect, it } from "vitest";

import {
  DA_BLOB_HAVE_MAX_IDS,
  DA_BLOB_MAX_BYTES,
  DA_GOSSIP_MESSAGE_MAX_BYTES,
} from "../src/da-blob.constants.js";
import {
  DaBlobProtocolFrames,
  decodeDaBlobByIdRequest,
  decodeDaBlobByIdResponse,
  decodeDaBlobHave,
  decodeDaManifestByHeaderRequest,
  decodeDaManifestByHeaderResponse,
  encodeDaBlobByIdRequest,
  encodeDaBlobByIdResponse,
  encodeDaBlobHave,
  encodeDaManifestByHeaderRequest,
  encodeDaManifestByHeaderResponse,
} from "../src/da-messages.frames.js";
import type { DaBlockManifest } from "../src/da-messages.gossip.js";
import {
  encodeDaStreamFrame,
  readSingleDaStreamFrame,
} from "../src/da-stream-codec.js";
import { expectWireReason } from "./da-blob.fixtures.js";

type Frame = (typeof DaBlobProtocolFrames)[keyof typeof DaBlobProtocolFrames];

/** Frames `payload` and reads it back as the receiving side would. */
const overStream = (payload: Uint8Array, frame: Frame) =>
  readSingleDaStreamFrame([encodeDaStreamFrame(payload, frame)], frame);

const ids = (count: number) =>
  Array.from({ length: count }, (_, n) => {
    const id = Buffer.alloc(32);
    id.writeUInt32BE(n, 0);
    return id;
  });

const manifest: DaBlockManifest = {
  deploymentFingerprint: Buffer.alloc(28, 1),
  header: Buffer.alloc(200, 2),
  blobs: [{ blobId: Buffer.alloc(32, 3), byteLength: 4_000 }],
};

describe("blob-have frames", () => {
  it("carries exactly the most ids in one frame", async () => {
    const all = ids(DA_BLOB_HAVE_MAX_IDS);
    const payload = await overStream(
      encodeDaBlobHave(all),
      DaBlobProtocolFrames.blobHave,
    );
    expect(decodeDaBlobHave(payload)).toEqual(all);
  });

  it("carries one id", async () => {
    const one = ids(1);
    expect(
      decodeDaBlobHave(
        await overStream(encodeDaBlobHave(one), DaBlobProtocolFrames.blobHave),
      ),
    ).toEqual(one);
  });

  it("refuses one id more, and none", async () => {
    const over = ids(DA_BLOB_HAVE_MAX_IDS + 1);
    await expectWireReason(() => encodeDaBlobHave(over), "blob_count");
    await expectWireReason(
      () => decodeDaBlobHave(Buffer.concat(over)),
      "blob_count",
    );
    const tooLong = encodeDaStreamFrame(Buffer.concat(over), {
      maxFrameBytes: over.length * 32,
    });
    await expect(
      readSingleDaStreamFrame([tooLong], DaBlobProtocolFrames.blobHave),
    ).rejects.toThrow(/exceeds 65536 bytes/u);
    await expectWireReason(() => encodeDaBlobHave([]), "blob_count");
    await expectWireReason(
      () => decodeDaBlobHave(Buffer.alloc(0)),
      "blob_count",
    );
  });

  it("refuses bytes that are not whole ids", async () => {
    await expectWireReason(
      () => decodeDaBlobHave(Buffer.alloc(33)),
      "field_length",
    );
    await expectWireReason(
      () => encodeDaBlobHave([Buffer.alloc(31)]),
      "field_length",
    );
  });

  it("hands back copies of the ids, not views into the frame", () => {
    const frame = Buffer.concat(ids(2));
    const decoded = decodeDaBlobHave(frame);
    frame.fill(0xff);
    expect(decoded).toEqual(ids(2));
  });
});

describe("blob-by-id frames", () => {
  it("carries one blob id as the request", async () => {
    const [id] = ids(1);
    const payload = await overStream(
      encodeDaBlobByIdRequest(id!),
      DaBlobProtocolFrames.blobByIdRequest,
    );
    expect(decodeDaBlobByIdRequest(payload)).toEqual(id);
  });

  it.each([31, 33])("refuses a %i-byte id", async (length) => {
    await expectWireReason(
      () => encodeDaBlobByIdRequest(Buffer.alloc(length)),
      "field_length",
    );
    await expectWireReason(
      () => decodeDaBlobByIdRequest(Buffer.alloc(length)),
      "field_length",
    );
  });

  it("carries a blob of exactly the limit, and refuses one byte more", async () => {
    const blob = Buffer.alloc(DA_BLOB_MAX_BYTES, 7);
    const payload = await overStream(
      encodeDaBlobByIdResponse({ status: "found", value: blob }),
      DaBlobProtocolFrames.blobByIdResponse,
    );
    const found = decodeDaBlobByIdResponse(payload);
    expect(found.status === "found" && found.value.length).toBe(
      DA_BLOB_MAX_BYTES,
    );
    const over = Buffer.alloc(DA_BLOB_MAX_BYTES + 1);
    await expectWireReason(
      () => encodeDaBlobByIdResponse({ status: "found", value: over }),
      "blob_length",
    );
    await expectWireReason(() => decodeDaBlobByIdResponse(over), "blob_length");
    expect(() =>
      encodeDaStreamFrame(over, DaBlobProtocolFrames.blobByIdResponse),
    ).toThrow(/exceeds/u);
  });

  it("answers not_found with an empty frame", async () => {
    const payload = await overStream(
      encodeDaBlobByIdResponse({ status: "not_found" }),
      DaBlobProtocolFrames.blobByIdResponse,
    );
    expect(payload.length).toBe(0);
    expect(decodeDaBlobByIdResponse(payload)).toEqual({ status: "not_found" });
  });

  it("refuses to send an empty blob, which would read as not_found", async () => {
    await expectWireReason(
      () =>
        encodeDaBlobByIdResponse({ status: "found", value: Buffer.alloc(0) }),
      "blob_length",
    );
  });
});

describe("manifest-by-header frames", () => {
  it("carries one header hash as the request", async () => {
    const hash = Buffer.alloc(28, 9);
    const payload = await overStream(
      encodeDaManifestByHeaderRequest(hash),
      DaBlobProtocolFrames.manifestByHeaderRequest,
    );
    expect(decodeDaManifestByHeaderRequest(payload)).toEqual(hash);
  });

  it.each([27, 29])("refuses a %i-byte header hash", async (length) => {
    await expectWireReason(
      () => encodeDaManifestByHeaderRequest(Buffer.alloc(length)),
      "field_length",
    );
    await expectWireReason(
      () => decodeDaManifestByHeaderRequest(Buffer.alloc(length)),
      "field_length",
    );
  });

  it("carries the manifest or not_found", async () => {
    const found = await overStream(
      encodeDaManifestByHeaderResponse({ status: "found", value: manifest }),
      DaBlobProtocolFrames.manifestByHeaderResponse,
    );
    expect(decodeDaManifestByHeaderResponse(found)).toEqual({
      status: "found",
      value: manifest,
    });
    const missing = await overStream(
      encodeDaManifestByHeaderResponse({ status: "not_found" }),
      DaBlobProtocolFrames.manifestByHeaderResponse,
    );
    expect(decodeDaManifestByHeaderResponse(missing)).toEqual({
      status: "not_found",
    });
  });

  it("bounds the response frame by the gossip message limit", () => {
    expect(DaBlobProtocolFrames.manifestByHeaderResponse.maxFrameBytes).toBe(
      DA_GOSSIP_MESSAGE_MAX_BYTES,
    );
  });
});
