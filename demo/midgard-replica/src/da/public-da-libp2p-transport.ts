import { DaBlobProtocol } from "@al-ft/midgard-core/da-blob";
import { DaBlobProtocolFrames } from "@al-ft/midgard-core/da-messages";
import {
  type DaStreamChunk,
  decodeDaStreamFrames,
  encodeDaStreamFrame,
  readSingleDaStreamFrame,
} from "@al-ft/midgard-core/da-stream-codec";
import {
  DA_PUBLIC_RETAINED_DA_PROTOCOLS,
  DA_PUBLIC_RETAINED_DA_REQUESTS_PER_PEER,
  DA_TRANSPORT_LIMITS,
  daRequestResponseProtocolId,
} from "@al-ft/midgard-core/da-transport";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { peerIdFromString } from "@libp2p/peer-id";
import { ping } from "@libp2p/ping";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p, type Libp2pOptions } from "libp2p";

import type {
  ReplicaPublicDaAdmission,
  WatcherPublicDaLibp2pTransportV1,
  WatcherPublicDaRequest,
} from "./public-da-client.js";
import { RetainedDaRequestPermits } from "./request-permits.js";

type PublicDaStream = AsyncIterable<DaStreamChunk> & {
  readonly writeStatus?: string;
  send(data: Uint8Array): boolean;
  onDrain?(): Promise<void>;
  close(): Promise<void>;
  abort(error: Error): void;
};

type PublicDaRuntimeNode = {
  start(): Promise<void>;
  stop(): Promise<void>;
  dialProtocol(
    peer: unknown,
    protocol: string,
    options: { readonly signal: AbortSignal; readonly negotiateFully: false },
  ): Promise<PublicDaStream>;
  getConnections(peerId: unknown): readonly {
    readonly remotePeer: { toString(): string };
  }[];
};

export type WatcherPublicDaLibp2pFactory = (
  options: Libp2pOptions,
) => Promise<PublicDaRuntimeNode>;

export type WatcherPublicDaLibp2pTransportOptions = Readonly<{
  libp2pFactory?: WatcherPublicDaLibp2pFactory;
  maxFrameBytes?: number;
  assertDeploymentIdentity?: (
    identity: ReplicaPublicDaAdmission["deploymentIdentity"],
  ) => void;
}>;

/** Real TCP + Noise + Yamux public DA client transport. No discovery or inbound DA APIs. */
export class WatcherPublicDaLibp2pTransport
  implements WatcherPublicDaLibp2pTransportV1
{
  private readonly maxFrameBytes: number;
  private readonly factory: WatcherPublicDaLibp2pFactory;
  private readonly assertDeploymentIdentity?: (
    identity: ReplicaPublicDaAdmission["deploymentIdentity"],
  ) => void;
  private node?: PublicDaRuntimeNode;
  private readonly byPeer = new Map<string, RetainedDaRequestPermits>();

  constructor(options: WatcherPublicDaLibp2pTransportOptions = {}) {
    this.maxFrameBytes =
      options.maxFrameBytes ?? DA_TRANSPORT_LIMITS.maxPayloadBytes;
    if (!Number.isSafeInteger(this.maxFrameBytes) || this.maxFrameBytes <= 0) {
      throw new RangeError(
        "public DA maxFrameBytes must be a positive safe integer",
      );
    }
    this.factory = options.libp2pFactory ?? defaultLibp2pFactory;
    this.assertDeploymentIdentity = options.assertDeploymentIdentity;
  }

  async start(signal?: AbortSignal): Promise<void> {
    if (this.node !== undefined) return;
    signal?.throwIfAborted();
    const node = await this.factory({
      start: false,
      transports: [tcp()],
      connectionEncrypters: [noise()],
      streamMuxers: [
        yamux({
          // The standard ping protocol permits two overlapping inbound streams
          // while the remote closes one and opens its successor. No inbound
          // DA handlers or new inbound TCP connections are admitted.
          maxInboundStreams: 2,
          maxMessageSize: this.maxFrameBytes,
        }),
      ],
      services: { ping: ping() },
      connectionGater: {
        denyInboundConnection: () => true,
        denyInboundEncryptedConnection: () => true,
        denyInboundUpgradedConnection: () => true,
        denyInboundRelayReservation: () => true,
        denyInboundRelayedConnection: () => true,
        denyOutboundRelayedConnection: () => true,
      },
    });
    this.node = node;
    const onAbort = () => {
      void node.stop().catch(() => undefined);
    };
    signal?.addEventListener("abort", onAbort, { once: true });
    try {
      signal?.throwIfAborted();
      await node.start();
      signal?.throwIfAborted();
    } catch (error) {
      this.node = undefined;
      await node.stop();
      throw error;
    } finally {
      signal?.removeEventListener("abort", onAbort);
    }
  }

  async stop(): Promise<void> {
    const node = this.node;
    this.node = undefined;
    this.byPeer.clear();
    await node?.stop();
  }

  async request(request: WatcherPublicDaRequest): Promise<Uint8Array> {
    const node = this.node;
    if (node === undefined) {
      throw new Error("watcher public DA libp2p transport is not started");
    }
    const { signal, protocolId, peerId: expectedPeerId } = request;
    signal.throwIfAborted();
    const requestFrame = encodeWatcherPublicDaFrame(
      request.requestCbor,
      this.maxFrameBytes,
    );
    const { address, peerId } = parseExpectedPeerWith(
      request,
      this.assertDeploymentIdentity,
    );
    const readProtocol = DA_PUBLIC_RETAINED_DA_PROTOCOLS.find(
      (protocol) => protocol === request.protocol,
    );
    const fingerprint = protocolId.split("/")[2] ?? "";
    const retryRead =
      readProtocol !== undefined &&
      /^[0-9a-f]{56}$/.test(fingerprint) &&
      protocolId === daRequestResponseProtocolId(fingerprint, readProtocol);
    const response =
      request.protocol === DaBlobProtocol.manifestByHeader
        ? DaBlobProtocolFrames.manifestByHeaderResponse
        : request.protocol === DaBlobProtocol.blobById
          ? DaBlobProtocolFrames.blobByIdResponse
          : undefined;
    // Sibling headers and snapshot downloads share one remote listener
    // allowance, even when they come from different reader leases.
    let permits = this.byPeer.get(expectedPeerId);
    if (permits === undefined) {
      permits = new RetainedDaRequestPermits(
        DA_PUBLIC_RETAINED_DA_REQUESTS_PER_PEER,
      );
      this.byPeer.set(expectedPeerId, permits);
    }
    for (let attempt = 1; ; attempt += 1) {
      const release = await permits.acquire(signal);
      let stream: PublicDaStream | undefined;
      let onAbort: (() => void) | undefined;
      let phase = "dial";
      try {
        signal.throwIfAborted();
        if (this.node !== node)
          throw new Error(
            "watcher public DA libp2p transport stopped during request",
          );
        stream = await node.dialProtocol(address, protocolId, {
          signal,
          negotiateFully: false,
        });
        phase = "authenticate";
        assertAuthenticatedPeer(node, peerId, expectedPeerId);
        signal.throwIfAborted();
        if (this.node !== node)
          throw new Error(
            "watcher public DA libp2p transport stopped during dial",
          );
        const activeStream = stream;
        onAbort = (): void =>
          activeStream.abort(
            signal.reason instanceof Error
              ? signal.reason
              : new Error("public DA request aborted"),
          );
        signal.addEventListener("abort", onAbort, { once: true });
        phase = "write";
        if (!stream.send(requestFrame)) await stream.onDrain?.();
        phase = "close";
        await stream.close();
        phase = "read";
        return await readSingleDaStreamFrame(stream, {
          allowEmpty: response?.allowEmpty ?? false,
          maxFrameBytes: Math.min(
            this.maxFrameBytes,
            response?.maxFrameBytes ?? this.maxFrameBytes,
          ),
        });
      } catch (cause) {
        const writeStatus = stream?.writeStatus;
        stream?.abort(
          cause instanceof Error
            ? cause
            : new Error("public DA request failed"),
        );
        signal.throwIfAborted();
        // Public read protocols only retrieve data. A closed stream may interrupt
        // negotiation, an underlying mux write, or a partial response. Discard
        // that attempt and repeat the identical read once, with its original
        // deadline. Authentication and framing failures are not closure errors.
        if (
          attempt === 1 &&
          retryRead &&
          this.node === node &&
          isClosedPublicDaStreamError(cause)
        )
          continue;
        const detail = (cause instanceof Error ? cause.message : String(cause))
          .replace(/[a-fA-F0-9]{128,}/g, "[hex omitted]")
          .slice(0, 1024);
        throw new Error(
          `public DA stream ${phase} failed (attempt ${attempt}, ${cause instanceof Error ? cause.name : "non-Error"}, writeStatus=${writeStatus ?? "unknown"}): ${detail}`,
          { cause },
        );
      } finally {
        release();
        if (onAbort !== undefined) {
          signal.removeEventListener("abort", onAbort);
        }
      }
    }
  }
}

const isClosedPublicDaStreamError = (cause: unknown): boolean => {
  if (!(cause instanceof Error)) return false;
  if (cause.name === "StreamStateError") {
    return (
      cause.message === "Cannot write to a stream that is closed" ||
      cause.message === "Cannot write to a stream that is closing"
    );
  }
  return [
    "StreamClosedError",
    "StreamResetError",
    "ConnectionClosedError",
    "ConnectionClosingError",
    "MuxerClosedError",
  ].includes(cause.name);
};

/** Exact unsigned 32-bit big-endian, one nonempty bounded frame. */
export const encodeWatcherPublicDaFrame = (
  payload: Uint8Array,
  maxFrameBytes = DA_TRANSPORT_LIMITS.maxPayloadBytes,
): Buffer => encodeDaStreamFrame(payload, { maxFrameBytes });

export const readWatcherPublicDaFrames = (
  chunks: AsyncIterable<DaStreamChunk>,
  maxFrameBytes = DA_TRANSPORT_LIMITS.maxPayloadBytes,
): AsyncGenerator<Buffer> => decodeDaStreamFrames(chunks, { maxFrameBytes });

const parseExpectedPeerWith = (
  request: WatcherPublicDaRequest,
  assertDeploymentIdentity?: (
    identity: ReplicaPublicDaAdmission["deploymentIdentity"],
  ) => void,
): {
  readonly address: ReturnType<typeof multiaddr>;
  readonly peerId: ReturnType<typeof peerIdFromString>;
} => {
  const address = multiaddr(request.multiaddr);
  const components = address.getComponents();
  const names = components.map((component) => component.name);
  // An ip4 peer is dialed only when the admitted config lists it exactly.
  // The config parser alone decides which ip4 peers a config may hold.
  let admittedIp4 = false;
  if (names[0] === "ip4" && request.admission !== undefined) {
    const { deploymentIdentity } = request.admission;
    assertDeploymentIdentity?.(deploymentIdentity);
    const config = request.admission.watcherConfig;
    admittedIp4 =
      config.targetNetwork === deploymentIdentity.network &&
      request.protocolId ===
        daRequestResponseProtocolId(
          deploymentIdentity.hubOraclePolicyId,
          request.protocol,
        ) &&
      config.da.peers.some(
        (peer) =>
          peer.identity === request.peerIdentity &&
          peer.peerId === request.peerId &&
          peer.multiaddr === request.multiaddr,
      );
  }
  if (
    names.length !== 3 ||
    (names[0] !== "dns4" && names[0] !== "dns6" && !admittedIp4) ||
    names[1] !== "tcp" ||
    names[2] !== "p2p"
  ) {
    throw new Error("watcher public DA requires a direct TCP DNS multiaddr");
  }
  const embeddedPeerId = components[2]?.value;
  if (embeddedPeerId !== request.peerId) {
    throw new Error("watcher public DA peer id does not match multiaddr");
  }
  return { address, peerId: peerIdFromString(request.peerId) };
};

const assertAuthenticatedPeer = (
  node: PublicDaRuntimeNode,
  peerId: ReturnType<typeof peerIdFromString>,
  expectedPeerId: string,
): void => {
  if (
    !node
      .getConnections(peerId)
      .some((connection) => connection.remotePeer.toString() === expectedPeerId)
  ) {
    throw new Error(
      "Noise-authenticated remote peer does not match configured peer id",
    );
  }
};

const defaultLibp2pFactory: WatcherPublicDaLibp2pFactory = async (
  options,
): Promise<PublicDaRuntimeNode> =>
  createLibp2p(options) as Promise<PublicDaRuntimeNode>;
