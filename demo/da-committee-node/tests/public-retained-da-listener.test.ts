import { DaBlobProtocol, daBlobProtocolId } from "@al-ft/midgard-core/da-blob";
import { loadDaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";
import { encodeDaManifestByHeaderRequest } from "@al-ft/midgard-core/da-messages";
import {
  encodeDaStreamFrame,
  readSingleDaStreamFrame,
  writeDaStreamFrame,
} from "@al-ft/midgard-core/da-stream-codec";
import { DA_PUBLIC_RETAINED_DA_PROTOCOLS } from "@al-ft/midgard-core/da-transport";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import type { Stream } from "@libp2p/interface";
import { ping, PING_PROTOCOL } from "@libp2p/ping";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p, type Libp2p } from "libp2p";
import { describe, expect, it, vi } from "vitest";

import { PublicRetainedDaListener } from "../src/da/libp2p/PublicRetainedDaListener.js";
import { stopPublicRetainedDaRuntime } from "../src/public-retained-da-runtime.js";
import { nothingRetained } from "./helpers/public-retained-da-listener.js";
const DEPLOYMENT_FINGERPRINT = "a1".repeat(28);
const publicRetainedDaConfig = (peerId: string) => ({
  peerId,
  privateKeySource: "seed:" + "5a".repeat(32),
  listenMultiaddrs: ["/ip4/127.0.0.1/tcp/0"],
  announceMultiaddrs: [],
  protocols: DA_PUBLIC_RETAINED_DA_PROTOCOLS,
  limits: {
    maxStreamsPerPeer: 4,
    maxInflightRequests: 8,
    maxInflightRequestsPerPeer: 2,
    requestTimeoutMs: 2000,
  },
});

describe("public retained-DA listener", () => {
  it("keeps bidirectional heartbeats alive beside eight held DA reads without admitting a ninth read", async () => {
    const identity = await loadDaLibp2pIdentity(`seed:${"5e".repeat(32)}`);
    let server: Libp2p | undefined;
    const listener = new PublicRetainedDaListener({
      deploymentFingerprint: DEPLOYMENT_FINGERPRINT,
      config: {
        ...publicRetainedDaConfig(identity.peerId),
        limits: {
          maxStreamsPerPeer: 8,
          maxInflightRequests: 16,
          maxInflightRequestsPerPeer: 16,
          requestTimeoutMs: 20_000,
        },
      },
      privateKey: identity.privateKey,
      ...nothingRetained,
      libp2pFactory: async (options) => {
        server = await createLibp2p(options);
        return server;
      },
    });
    const client = await createLibp2p({
      start: false,
      transports: [tcp()],
      connectionEncrypters: [noise()],
      streamMuxers: [yamux({ maxInboundStreams: 2, maxOutboundStreams: 10 })],
      services: { ping: ping() },
    });
    const held: Stream[] = [];
    try {
      await listener.start();
      await client.start();
      const address = listener.getMultiaddrs()[0];
      if (address === undefined || server === undefined)
        throw new Error("missing public DA listener");
      const manifest = daBlobProtocolId(
        DEPLOYMENT_FINGERPRINT,
        DaBlobProtocol.manifestByHeader,
      );
      // Negotiated reads wait for their request frame while occupying all
      // eight DA permits. The heartbeat must still negotiate in both directions.
      for (let index = 0; index < 8; index += 1) {
        held.push(
          await client.dialProtocol(multiaddr(address), manifest, {
            negotiateFully: true,
            signal: AbortSignal.timeout(2_000),
          }),
        );
      }
      const clientConnection = client.getConnections()[0];
      const serverConnection = server.getConnections()[0];
      expect(clientConnection).toBeDefined();
      expect(serverConnection).toBeDefined();
      expect(clientConnection.rtt).toBeUndefined();
      expect(serverConnection.rtt).toBeUndefined();

      // Different protocol: rejection must come from aggregate DA admission,
      // not the manifest handler's separate per-protocol stream limit.
      await expect(
        (async () => {
          const excess = await client.dialProtocol(
            multiaddr(address),
            daBlobProtocolId(DEPLOYMENT_FINGERPRINT, DaBlobProtocol.blobById),
            { negotiateFully: true, signal: AbortSignal.timeout(2_000) },
          );
          try {
            await readSingleDaStreamFrame(excess);
          } finally {
            excess.abort(new Error("overload test finished"));
          }
        })(),
      ).rejects.toThrow();

      // Leave the production monitor defaults enabled: its first heartbeat
      // arrives after ten seconds. Both RTTs require a successful monitor read.
      await vi.waitFor(
        () => {
          expect(clientConnection.rtt).toEqual(expect.any(Number));
          expect(serverConnection.rtt).toEqual(expect.any(Number));
        },
        { timeout: 12_000, interval: 25 },
      );
      expect(client.getConnections()).toEqual([clientConnection]);
      expect(server.getConnections()).toEqual([serverConnection]);
      expect(clientConnection.status).toBe("open");
      expect(serverConnection.status).toBe("open");
      expect([...server.getProtocols()].sort()).toEqual(
        [...listener.protocols, PING_PROTOCOL].sort(),
      );
      expect(client.getProtocols()).toEqual([PING_PROTOCOL]);

      const request = encodeDaManifestByHeaderRequest(Buffer.alloc(28));
      await Promise.all(
        held.map(async (stream) => {
          await writeDaStreamFrame(stream, request, { close: true });
          const response = await readSingleDaStreamFrame(stream, {
            allowEmpty: true,
          });
          expect(response).toHaveLength(0);
        }),
      );
      expect(listener.getActivePeerPermitCountForTest()).toBe(0);
    } finally {
      for (const stream of held)
        stream.abort(new Error("heartbeat test finished"));
      await client.stop();
      await listener.stop();
    }
  }, 20_000);

  it("installs only public read handlers and ping with no gossip or outbound dialing", async () => {
    const identity = await loadDaLibp2pIdentity(`seed:${"5b".repeat(32)}`);
    const handled: string[] = [];
    const handlers = new Map<
      string,
      (stream: unknown, connection: unknown) => Promise<void> | void
    >();
    let options: Record<string, unknown> | undefined;
    const listener = new PublicRetainedDaListener({
      deploymentFingerprint: DEPLOYMENT_FINGERPRINT,
      config: publicRetainedDaConfig(identity.peerId),
      ...nothingRetained,
      privateKey: identity.privateKey,
      libp2pFactory: async (capturedOptions) => {
        options = capturedOptions as Record<string, unknown>;
        return {
          start: async (): Promise<void> => undefined,
          stop: async (): Promise<void> => undefined,
          handle: async (protocol, handler): Promise<void> => {
            handled.push(protocol);
            handlers.set(protocol, handler);
          },
          unhandle: async (): Promise<void> => undefined,
        };
      },
    });

    await listener.start();
    expect(handled).toEqual([
      daBlobProtocolId(DEPLOYMENT_FINGERPRINT, DaBlobProtocol.manifestByHeader),
      daBlobProtocolId(DEPLOYMENT_FINGERPRINT, DaBlobProtocol.blobById),
    ]);
    expect(options).toMatchObject({
      start: false,
      addresses: {
        listen: ["/ip4/127.0.0.1/tcp/0"],
      },
    });
    expect(Object.keys(options?.services ?? {})).toEqual(["ping"]);
    expect(options).not.toHaveProperty("peerDiscovery");
    const gater = options?.connectionGater as {
      readonly denyDialPeer?: () => boolean;
      readonly denyOutboundConnection?: () => boolean;
      readonly denyInboundEncryptedConnection?: () => boolean;
    };
    expect(gater.denyDialPeer?.()).toBe(true);
    expect(gater.denyOutboundConnection?.()).toBe(true);
    expect(gater.denyInboundEncryptedConnection).toBeUndefined();
    const manifestHandler = handlers.get(
      daBlobProtocolId(DEPLOYMENT_FINGERPRINT, DaBlobProtocol.manifestByHeader),
    );
    if (manifestHandler === undefined)
      throw new Error("missing manifest handler");
    for (let index = 0; index < 32; index += 1) {
      const sent: Buffer[] = [];
      await manifestHandler(
        {
          async *[Symbol.asyncIterator](): AsyncGenerator<Uint8Array> {
            yield encodeDaStreamFrame(
              encodeDaManifestByHeaderRequest(Buffer.alloc(28)),
            );
          },
          send: (data: Uint8Array): boolean => {
            sent.push(Buffer.from(data));
            return true;
          },
          close: async (): Promise<void> => undefined,
          abort: (): void => undefined,
        },
        { remotePeer: { toString: () => `sybil-${index.toString()}` } },
      );
      expect(sent).toHaveLength(1);
      expect(listener.getActivePeerPermitCountForTest()).toBe(0);
    }
    await listener.stop();
  });

  it("aborts a stalled public request at its deadline and rejects overload without queueing", async () => {
    const identity = await loadDaLibp2pIdentity(`seed:${"5c".repeat(32)}`);
    const handlers = new Map<
      string,
      (stream: unknown, connection: unknown) => Promise<void> | void
    >();
    const listener = new PublicRetainedDaListener({
      deploymentFingerprint: DEPLOYMENT_FINGERPRINT,
      config: {
        ...publicRetainedDaConfig(identity.peerId),
        limits: {
          maxStreamsPerPeer: 4,
          maxInflightRequests: 1,
          maxInflightRequestsPerPeer: 1,
          requestTimeoutMs: 25,
        },
      },
      ...nothingRetained,
      privateKey: identity.privateKey,
      libp2pFactory: async () => ({
        start: async (): Promise<void> => undefined,
        stop: async (): Promise<void> => undefined,
        handle: async (protocol, handler): Promise<void> => {
          handlers.set(protocol, handler);
        },
        unhandle: async (): Promise<void> => undefined,
      }),
    });
    await listener.start();
    const manifestHandler = handlers.get(
      daBlobProtocolId(DEPLOYMENT_FINGERPRINT, DaBlobProtocol.manifestByHeader),
    );
    if (manifestHandler === undefined)
      throw new Error("missing manifest handler");

    let rejectRead!: (error: Error) => void;
    const stalledRead = new Promise<never>((_resolve, reject) => {
      rejectRead = reject;
    });
    const abort = vi.fn((error: Error) => rejectRead(error));
    const stalledStream = {
      abort,
      async *[Symbol.asyncIterator](): AsyncGenerator<Uint8Array> {
        await stalledRead;
      },
    };
    const first = manifestHandler(stalledStream, {
      remotePeer: { toString: () => "unlisted-noise-peer" },
    });
    const rejectedOverloadStream = {
      abort: vi.fn(),
      async *[Symbol.asyncIterator](): AsyncGenerator<Uint8Array> {
        await new Promise<void>(() => undefined);
      },
    };
    await expect(
      manifestHandler(rejectedOverloadStream, {
        remotePeer: { toString: () => "different-noise-peer" },
      }),
    ).rejects.toThrow(/overloaded/u);
    expect(rejectedOverloadStream.abort).toHaveBeenCalledOnce();
    await expect(first).rejects.toThrow(/exceeded the 25ms deadline/u);
    expect(abort).toHaveBeenCalledOnce();
    await listener.stop();
  });

  it("tears down every protocol and the runtime after an unhandle failure", async () => {
    const identity = await loadDaLibp2pIdentity(`seed:${"5d".repeat(32)}`);
    const unhandled: string[] = [];
    const stop = vi.fn(async (): Promise<void> => undefined);
    const listener = new PublicRetainedDaListener({
      deploymentFingerprint: DEPLOYMENT_FINGERPRINT,
      config: publicRetainedDaConfig(identity.peerId),
      ...nothingRetained,
      privateKey: identity.privateKey,
      libp2pFactory: async () => ({
        start: async (): Promise<void> => undefined,
        stop,
        handle: async (): Promise<void> => undefined,
        unhandle: async (protocol): Promise<void> => {
          unhandled.push(protocol);
          if (unhandled.length === 1) throw new Error("first unhandle failed");
        },
      }),
    });
    await listener.start();
    await expect(listener.stop()).rejects.toBeInstanceOf(AggregateError);
    expect(unhandled).toEqual(listener.protocols);
    expect(stop).toHaveBeenCalledOnce();
    expect(listener.isStarted()).toBe(false);
    await expect(listener.stop()).resolves.toBeUndefined();
  });

  it("attempts listener and store shutdown even when both fail", async () => {
    const listenerStop = vi.fn(async (): Promise<void> => {
      throw new Error("listener failure");
    });
    const storeClose = vi.fn(async (): Promise<void> => {
      throw new Error("store failure");
    });
    await expect(
      stopPublicRetainedDaRuntime({
        listener: { stop: listenerStop },
        store: { close: storeClose },
      }),
    ).rejects.toBeInstanceOf(AggregateError);
    expect(listenerStop).toHaveBeenCalledOnce();
    expect(storeClose).toHaveBeenCalledOnce();
  });
});
