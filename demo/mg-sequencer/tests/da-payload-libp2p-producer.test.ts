import { mkdtemp, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  daBlobId,
  DaBlobProtocol,
  daBlobProtocolId,
} from "@al-ft/midgard-core/da-blob";
import { loadDaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";
import { encodeDaBlockManifest } from "@al-ft/midgard-core/da-messages";
import {
  encodeDaStreamFrame,
  readSingleDaStreamFrame,
} from "@al-ft/midgard-core/da-stream-codec";
import { describe, expect, it } from "vitest";

import { writeSharedFrameChunks } from "../src/da/libp2p-producer.create-da-libp2p-producer-transport.js";
import {
  createDaLibp2pProducerProbeTransport,
  createDaLibp2pRetainedPayloadRequestHandlers,
  type DaProducerProbeTransport,
  type DaProducerStream,
  parseDaProducerPublicationManifest,
  runDaLibp2pPreflight,
  runDaLibp2pPreflightFromEnv,
} from "../src/da/libp2p-producer.js";
import {
  closeServer,
  DEPLOYMENT,
  listenOnLoopback,
  manifestFixture,
  parseManifestFixture,
  PEER_A,
  PEER_B,
  PEER_C,
  PRODUCER_PRIVATE_KEY_SOURCE,
  runtimeManifestFixture,
  serverPort,
} from "./da-payload-libp2p-producer.manifest-fixture.js";

describe("libp2p DA producer", () => {
  it("serves retained manifests and blobs in the deployment namespace, with empty misses", async () => {
    const manifest = parseManifestFixture();
    const headerHash = Buffer.alloc(28, 4);
    const blob = Buffer.from([0x41, 1]);
    const id = daBlobId(blob);
    const block = encodeDaBlockManifest({
      deploymentFingerprint: Buffer.from(DEPLOYMENT, "hex"),
      header: Buffer.alloc(32, 1),
      blobs: [{ blobId: id, byteLength: blob.length }],
    });
    const handlers = createDaLibp2pRetainedPayloadRequestHandlers({
      manifest,
      retrieveByHeaderHash: async (key) =>
        key.equals(headerHash) ? block : undefined,
      readBlob: async (key) => (key.equals(id) ? blob : undefined),
    });
    const request = async (protocol: DaBlobProtocol, key: Buffer) => {
      const chunks: Buffer[] = [];
      const handler = handlers.get(daBlobProtocolId(DEPLOYMENT, protocol))!;
      await handler({
        async *[Symbol.asyncIterator]() {
          yield encodeDaStreamFrame(key);
        },
        send: (chunk) => {
          chunks.push(Buffer.from(chunk));
          return true;
        },
        close: async () => {},
      });
      return readSingleDaStreamFrame(chunks, { allowEmpty: true });
    };
    expect(await request(DaBlobProtocol.blobById, id)).toEqual(blob);
    expect(await request(DaBlobProtocol.manifestByHeader, headerHash)).toEqual(
      block,
    );
    expect(await request(DaBlobProtocol.blobById, Buffer.alloc(32))).toEqual(
      Buffer.alloc(0),
    );
    expect(
      await request(DaBlobProtocol.manifestByHeader, Buffer.alloc(28)),
    ).toEqual(Buffer.alloc(0));
    expect(
      handlers.has(
        daBlobProtocolId("cd".repeat(28), DaBlobProtocol.manifestByHeader),
      ),
    ).toBe(false);
  });
  it("rejects an oversized retained-payload request at its length prefix", async () => {
    const manifest = parseManifestFixture();
    if (manifest === null) {
      throw new Error("expected libp2p publication manifest");
    }
    const handlers = createDaLibp2pRetainedPayloadRequestHandlers({
      manifest,
      retrieveByHeaderHash: async () => undefined,
      readBlob: async () => undefined,
    });
    const handler = handlers.get(
      daBlobProtocolId(DEPLOYMENT, DaBlobProtocol.manifestByHeader),
    );
    if (handler === undefined) {
      throw new Error("missing manifest-by-header handler");
    }
    const oversizedPrefix = Buffer.alloc(4);
    oversizedPrefix.writeUInt32BE(manifest.maxPayloadBytes + 1, 0);
    let bodyChunksPulled = 0;
    let abortedWith: Error | undefined;
    const stream: DaProducerStream = {
      async *[Symbol.asyncIterator]() {
        yield oversizedPrefix;
        for (;;) {
          bodyChunksPulled += 1;
          yield Buffer.alloc(1024);
        }
      },
      send: () => {
        throw new Error("an oversized request must not get a response");
      },
      abort: (error) => {
        abortedWith = error;
      },
    };

    await expect(handler(stream)).rejects.toThrow(/exceeds/);
    expect(bodyChunksPulled).toBe(0);
    expect(abortedWith?.message).toMatch(/exceeds/);
  });

  it("writes one shared frame in zero-copy chunks and honors backpressure", async () => {
    const chunks: Uint8Array[] = [];
    let drains = 0;
    const frame = Buffer.from("0123456789abcdef", "utf8");
    const stream: DaProducerStream = {
      async *[Symbol.asyncIterator]() {},
      send: (chunk) => {
        chunks.push(chunk);
        return chunks.length !== 2;
      },
      onDrain: async () => {
        drains += 1;
      },
    };
    await writeSharedFrameChunks(stream, frame, 5);
    expect(Buffer.concat(chunks)).toEqual(frame);
    expect(chunks.map((chunk) => chunk.length)).toEqual([5, 5, 5, 1]);
    expect(drains).toBe(1);
    expect(chunks.every((chunk) => chunk.buffer === frame.buffer)).toBe(true);
  });

  it("preflights committee reachability with manifest-by-header probes", async () => {
    const manifest = parseManifestFixture();
    if (manifest === null) {
      throw new Error("expected libp2p publication manifest");
    }
    const requests: {
      readonly peerId: string;
      readonly protocolId: string;
    }[] = [];
    const transport: DaProducerProbeTransport = {
      localPeerId: () => PEER_C,
      request: async (peer, protocolId) => {
        requests.push({ peerId: peer.peerId, protocolId });
        return Buffer.alloc(0);
      },
    };

    const report = await runDaLibp2pPreflight({ manifest, transport });

    expect(report).toMatchObject({
      configured: true,
      mode: "bind-listen",
      passed: true,
      reachableCommitteePeers: 2,
      reachableCommitteeSignerIndexes: [0, 1],
      threshold: 2,
      listenCheck: {
        checked: true,
        status: "bound",
        listenMultiaddrs: ["/ip4/0.0.0.0/tcp/0"],
        announceMultiaddrs: [`/dns4/producer.example/tcp/4001/p2p/${PEER_C}`],
      },
      failures: [],
      warnings: [],
    });
    expect(requests.map((request) => request.peerId)).toEqual([PEER_A, PEER_B]);
    expect(requests[0]?.protocolId).toBe(
      daBlobProtocolId(DEPLOYMENT, DaBlobProtocol.manifestByHeader),
    );
    expect(report.peerResults).toEqual([
      expect.objectContaining({ peerId: PEER_A, status: "not_found" }),
      expect.objectContaining({ peerId: PEER_B, status: "not_found" }),
    ]);
  });

  it("reports dial-only preflight as a probe without listener validation", async () => {
    const manifest = parseManifestFixture();
    if (manifest === null) {
      throw new Error("expected libp2p publication manifest");
    }
    const transport: DaProducerProbeTransport = {
      localPeerId: () => PEER_C,
      request: async (peer) => {
        if (peer.peerId === PEER_B) {
          throw new Error("dial failed");
        }
        return Buffer.alloc(0);
      },
    };

    const report = await runDaLibp2pPreflight({
      manifest,
      transport,
      mode: "dial-only",
    });

    expect(report).toMatchObject({
      configured: true,
      mode: "dial-only",
      passed: false,
      reachableCommitteePeers: 1,
      reachableCommitteeSignerIndexes: [0],
      listenCheck: {
        checked: false,
        status: "skipped",
        listenMultiaddrs: ["/ip4/0.0.0.0/tcp/0"],
        announceMultiaddrs: [`/dns4/producer.example/tcp/4001/p2p/${PEER_C}`],
      },
      failures: expect.arrayContaining([
        expect.objectContaining({
          phase: "dial",
          kind: "peer_unreachable",
          peerId: PEER_B,
          signerIndex: 1,
        }),
        expect.objectContaining({
          phase: "dial",
          kind: "peer_unreachable",
          error: expect.stringContaining("below threshold"),
        }),
      ]),
    });
    expect(report.warnings).toEqual([
      expect.stringContaining("does not bind, announce, or validate"),
    ]);
  });

  it("fails closed when an injected preflight transport has the wrong peer id", async () => {
    const manifest = parseManifestFixture();
    if (manifest === null) {
      throw new Error("expected libp2p publication manifest");
    }
    const transport: DaProducerProbeTransport = {
      localPeerId: () => "producer-peer",
      request: async () => {
        throw new Error("identity failure should happen before peer probes");
      },
    };

    const report = await runDaLibp2pPreflight({
      manifest,
      transport,
      mode: "dial-only",
    });

    expect(report).toMatchObject({
      configured: true,
      mode: "dial-only",
      passed: false,
      reachableCommitteeSignerIndexes: [],
      peerResults: [],
      listenCheck: {
        checked: false,
        status: "skipped",
      },
      failures: [
        expect.objectContaining({
          phase: "identity",
          kind: "identity_mismatch",
        }),
      ],
    });
  });

  it("classifies bind-listen startup port conflicts as structured preflight JSON", async () => {
    const server = await listenOnLoopback();
    const tmp = await mkdtemp(join(tmpdir(), "midgard-da-libp2p-"));
    try {
      const port = serverPort(server);
      const identity = await loadDaLibp2pIdentity(PRODUCER_PRIVATE_KEY_SOURCE);
      const manifestPath = join(tmp, "manifest.json");
      await writeFile(
        manifestPath,
        JSON.stringify(runtimeManifestFixture(identity.peerId, port)),
      );

      const report = await runDaLibp2pPreflightFromEnv({
        MIDGARD_DEPLOYMENT_MANIFEST_PATH: manifestPath,
        DA_LIBP2P_PRIVATE_KEY_SOURCE: PRODUCER_PRIVATE_KEY_SOURCE,
      });

      expect(report).toMatchObject({
        configured: true,
        mode: "bind-listen",
        passed: false,
        reachableCommitteeSignerIndexes: [],
        listenCheck: {
          checked: true,
          status: "failed",
        },
        failures: [
          expect.objectContaining({
            phase: "listen",
            kind: "producer_port_already_bound",
          }),
        ],
      });
      expect(report.listenCheck.error).toContain("EADDRINUSE");
    } finally {
      await closeServer(server);
      await rm(tmp, { recursive: true, force: true });
    }
  });

  it("starts dial-only probe transport without binding the producer listen address", async () => {
    const server = await listenOnLoopback();
    try {
      const port = serverPort(server);
      const identity = await loadDaLibp2pIdentity(PRODUCER_PRIVATE_KEY_SOURCE);
      const manifest = parseDaProducerPublicationManifest(
        runtimeManifestFixture(identity.peerId, port),
        { DA_LIBP2P_PRIVATE_KEY_SOURCE: PRODUCER_PRIVATE_KEY_SOURCE },
      );
      if (manifest === null) {
        throw new Error("expected libp2p publication manifest");
      }

      const transport = await createDaLibp2pProducerProbeTransport(manifest, {
        mode: "dial-only",
      });
      try {
        expect("publish" in transport).toBe(false);
        expect("sign" in transport).toBe(false);
      } finally {
        await transport.close?.();
      }
    } finally {
      await closeServer(server);
    }
  });

  it("rejects an unsupported runtime-manifest schema", () => {
    const manifest = manifestFixture();
    manifest.schemaVersion = "midgard-da-libp2p-runtime-manifest-v999";

    expect(() => parseDaProducerPublicationManifest(manifest)).toThrow(
      /schemaVersion/,
    );
  });

  it("rejects missing or unknown runtime-manifest root and nested keys", () => {
    const cases: readonly {
      readonly mutate: (manifest: Record<string, unknown>) => void;
      readonly error: RegExp;
    }[] = [
      {
        mutate: (manifest) => {
          delete manifest.network;
        },
        error: /network is required/u,
      },
      {
        mutate: (manifest) => {
          manifest.unknown_root = true;
        },
        error: /unknown_root is unexpected/u,
      },
      {
        mutate: (manifest) => {
          const limits = (
            manifest.da_transport as Record<string, Record<string, unknown>>
          ).limits;
          limits.unknown_limit = 1;
        },
        error: /limits\.unknown_limit is unexpected/u,
      },
      {
        mutate: (manifest) => {
          const committee = manifest.da_committee as {
            members: Record<string, unknown>[];
          };
          delete committee.members[0]!.roles;
        },
        error: /members\[0\]\.roles is required/u,
      },
      {
        mutate: (manifest) => {
          (
            manifest.da_committee as { members: Record<string, unknown>[] }
          ).members[0]!.baseUrls = ["http://127.0.0.1:8787"];
        },
        error: /members\[0\]\.baseUrls is unexpected/u,
      },
    ];

    for (const testCase of cases) {
      const manifest = manifestFixture();
      testCase.mutate(manifest);
      expect(() => parseDaProducerPublicationManifest(manifest)).toThrow(
        testCase.error,
      );
    }
  });
});
