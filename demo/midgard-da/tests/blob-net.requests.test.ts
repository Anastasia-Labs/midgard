import { randomBytes } from "node:crypto";

import {
  DA_BLOB_MAX_BYTES,
  DA_PEER_MAX_REQUESTS_IN_FLIGHT,
  daBlobId,
  DaBlobProtocol,
  daBlobProtocolId,
} from "@al-ft/midgard-core/da-blob";
import {
  DaBlobProtocolFrames,
  type DaBlockManifest,
  encodeDaBlockManifest,
} from "@al-ft/midgard-core/da-messages";
import { readSingleDaStreamFrame } from "@al-ft/midgard-core/da-stream-codec";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  captureStreams,
  deferred,
  libp2pNodes,
  streamClosed,
} from "@al-ft/midgard-test-support/libp2p-nodes";
import type { Stream } from "@libp2p/interface";
import { blake2b } from "@noble/hashes/blake2.js";
import { describe, expect, it } from "vitest";

import {
  type DaBlobResponse,
  requestDaBlob,
  requestDaManifest,
  serveDaBlobById,
  serveDaManifestByHeader,
} from "../src/blob-net.js";

const FINGERPRINT = "ab".repeat(28);
const BLOB_BY_ID = daBlobProtocolId(FINGERPRINT, DaBlobProtocol.blobById);

const startNode = libp2pNodes(DA_TRANSPORT_LIMITS);

const connectedPair = async () => {
  const [client, server] = await Promise.all([startNode(), startNode()]);
  const connection = await client.dial(server.getMultiaddrs());
  return { client, server, connection };
};

const randomBlob = (size = 4_096) => {
  const bytes = randomBytes(size);
  return { bytes, id: daBlobId(bytes) };
};

const keyOf = (bytes: Uint8Array) => Buffer.from(bytes).toString("hex");

const open = () => new AbortController().signal;

const expectFound = (response: DaBlobResponse, bytes: Buffer) => {
  expect(response.status).toBe("found");
  expect(response.status === "found" && response.blob.equals(bytes)).toBe(true);
};

/** A server that reads one request and then writes `respond`'s bytes raw,
 * outside the frame codec. */
const rawBlobServer = async (
  server: Parameters<typeof captureStreams>[0],
  respond: (stream: Stream) => void,
) =>
  captureStreams(server, BLOB_BY_ID, async (stream) => {
    await readSingleDaStreamFrame(stream, DaBlobProtocolFrames.blobByIdRequest);
    respond(stream);
  });

const lengthPrefix = (length: number) => {
  const prefix = Buffer.alloc(4);
  prefix.writeUInt32BE(length);
  return prefix;
};

describe("blob-by-id", () => {
  it("returns a held blob, checked against its id", async () => {
    const { server, connection } = await connectedPair();
    const blob = randomBlob();
    await serveDaBlobById(server, FINGERPRINT, async (id) =>
      id.equals(blob.id) ? blob.bytes : undefined,
    );
    expectFound(
      await requestDaBlob(connection, FINGERPRINT, blob.id, open()),
      blob.bytes,
    );
  });

  it("returns not_found for a blob the server does not hold", async () => {
    const { server, connection } = await connectedPair();
    await serveDaBlobById(server, FINGERPRINT, async () => undefined);
    expect(
      await requestDaBlob(connection, FINGERPRINT, randomBlob().id, open()),
    ).toEqual({ status: "not_found" });
  });

  it("returns wrong_bytes for a response that does not hash to the id", async () => {
    const { server, connection } = await connectedPair();
    await serveDaBlobById(server, FINGERPRINT, async () => randomBlob().bytes);
    expect(
      await requestDaBlob(connection, FINGERPRINT, randomBlob().id, open()),
    ).toEqual({ status: "wrong_bytes" });
  });

  it("returns wrong_bytes from a length prefix over the blob limit, without the bytes it declares", async () => {
    const { server, connection } = await connectedPair();
    const streams = await rawBlobServer(server, (stream) => {
      stream.send(lengthPrefix(DA_BLOB_MAX_BYTES + 1));
    });
    expect(
      await requestDaBlob(connection, FINGERPRINT, randomBlob().id, open()),
    ).toEqual({ status: "wrong_bytes" });
    await streamClosed(streams[0]);
    expect(streams[0].status).toBe("reset");
  });

  it("returns wrong_bytes from a server that sends more than a blob may have", async () => {
    const { server, connection } = await connectedPair();
    const streams = await rawBlobServer(server, (stream) => {
      stream.send(lengthPrefix(DA_BLOB_MAX_BYTES + 1));
      stream.send(randomBytes(DA_BLOB_MAX_BYTES + 1));
    });
    expect(
      await requestDaBlob(connection, FINGERPRINT, randomBlob().id, open()),
    ).toEqual({ status: "wrong_bytes" });
    await streamClosed(streams[0]);
    expect(streams[0].status).toBe("reset");
  });

  it("rejects when the caller aborts a request the server never answers, closing both ends", async () => {
    const { server, connection } = await connectedPair();
    const asked = deferred();
    const streams = await rawBlobServer(server, () => {
      asked.resolve();
    });
    const controller = new AbortController();
    const request = requestDaBlob(
      connection,
      FINGERPRINT,
      randomBlob().id,
      controller.signal,
    );
    await asked.promise;
    const clientStream = connection.streams.find(
      (stream) => stream.protocol === BLOB_BY_ID,
    );

    controller.abort();
    await expect(request).rejects.toMatchObject({ name: "AbortError" });
    expect(clientStream?.status).toBe("aborted");
    await streamClosed(streams[0]);
    expect(streams[0].status).toBe("reset");
  });

  it("round-trips a blob of the largest size, incompressible", async () => {
    const { server, connection } = await connectedPair();
    const blob = randomBlob(DA_BLOB_MAX_BYTES);
    await serveDaBlobById(server, FINGERPRINT, async () => blob.bytes);
    expectFound(
      await requestDaBlob(connection, FINGERPRINT, blob.id, open()),
      blob.bytes,
    );
  });

  it("completes eight requests in flight on one connection and resets a ninth", async () => {
    const { server, connection } = await connectedPair();
    const blobs = Array.from({ length: 10 }, () => randomBlob(1_024));
    const held = new Map(blobs.map((blob) => [keyOf(blob.id), blob.bytes]));
    const eightAsked = deferred();
    const release = deferred();
    let asked = 0;
    await serveDaBlobById(server, FINGERPRINT, async (id) => {
      asked += 1;
      if (asked === DA_PEER_MAX_REQUESTS_IN_FLIGHT) {
        eightAsked.resolve();
      }
      await release.promise;
      return held.get(keyOf(id));
    });

    const eight = Promise.allSettled(
      blobs
        .slice(0, DA_PEER_MAX_REQUESTS_IN_FLIGHT)
        .map((blob) => requestDaBlob(connection, FINGERPRINT, blob.id, open())),
    );
    await eightAsked.promise;
    // The server's libp2p resets the ninth stream once its protocol is
    // agreed, before the handler runs. The reset reaches the client before
    // or after it writes the request, so the request fails on the write
    // (StreamStateError) or on the read (StreamResetError).
    const ninth = await requestDaBlob(
      connection,
      FINGERPRINT,
      blobs[8].id,
      open(),
    ).then(
      () => undefined,
      (error: unknown) => error,
    );
    expect((ninth as Error | undefined)?.name).toMatch(
      /^Stream(Reset|State)Error$/,
    );
    expect(asked).toBe(DA_PEER_MAX_REQUESTS_IN_FLIGHT);

    release.resolve();
    const responses = await eight;
    responses.forEach((response, index) => {
      expect(response.status).toBe("fulfilled");
      if (response.status === "fulfilled") {
        expectFound(response.value, blobs[index].bytes);
      }
    });
    expectFound(
      await requestDaBlob(connection, FINGERPRINT, blobs[9].id, open()),
      blobs[9].bytes,
    );
  });
});

describe("manifest-by-header", () => {
  const manifestFor = (header: Buffer): DaBlockManifest => {
    const blob = randomBlob();
    return {
      deploymentFingerprint: Buffer.from(FINGERPRINT, "hex"),
      header,
      blobs: [{ blobId: blob.id, byteLength: blob.bytes.length }],
    };
  };
  // The SDK's header hash: blake2b-224 of the encoded header.
  const headerHashOf = (header: Uint8Array) =>
    Buffer.from(blake2b(header, { dkLen: 28 }));

  const serveManifests = async (
    held: (headerHash: Buffer) => Uint8Array | undefined,
  ) => {
    const { server, connection } = await connectedPair();
    await serveDaManifestByHeader(server, FINGERPRINT, async (headerHash) =>
      held(headerHash),
    );
    return connection;
  };

  it("returns the manifest held for a header hash, decoded and as sent", async () => {
    const manifest = manifestFor(randomBytes(300));
    const encoded = encodeDaBlockManifest(manifest);
    const headerHash = headerHashOf(manifest.header);
    const connection = await serveManifests((asked) =>
      asked.equals(headerHash) ? encoded : undefined,
    );

    const response = await requestDaManifest(
      connection,
      FINGERPRINT,
      headerHash,
      open(),
    );
    expect(response.status).toBe("found");
    if (response.status !== "found") {
      return;
    }
    expect(response.bytes.equals(encoded)).toBe(true);
    expect(Buffer.from(response.manifest.header).equals(manifest.header)).toBe(
      true,
    );
    expect(response.manifest.blobs).toHaveLength(1);
    expect(
      Buffer.from(response.manifest.blobs[0].blobId).equals(
        manifest.blobs[0].blobId,
      ),
    ).toBe(true);
  });

  it("returns not_found for a header the server holds no manifest for", async () => {
    const connection = await serveManifests(() => undefined);
    expect(
      await requestDaManifest(
        connection,
        FINGERPRINT,
        headerHashOf(randomBytes(300)),
        open(),
      ),
    ).toEqual({ status: "not_found" });
  });

  it("returns wrong_bytes for a manifest of another header", async () => {
    const other = encodeDaBlockManifest(manifestFor(randomBytes(300)));
    const connection = await serveManifests(() => other);
    expect(
      await requestDaManifest(
        connection,
        FINGERPRINT,
        headerHashOf(randomBytes(300)),
        open(),
      ),
    ).toEqual({ status: "wrong_bytes" });
  });

  it("returns wrong_bytes for bytes that do not decode as a manifest", async () => {
    const connection = await serveManifests(() => randomBytes(300));
    expect(
      await requestDaManifest(
        connection,
        FINGERPRINT,
        headerHashOf(randomBytes(300)),
        open(),
      ),
    ).toEqual({ status: "wrong_bytes" });
  });
});
