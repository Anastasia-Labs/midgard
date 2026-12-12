import { daBlobProtocolId } from "@al-ft/midgard-core/da-blob";
import { withDaRequestDeadline } from "@al-ft/midgard-core/da-request-deadline";
import {
  DA_PUBLIC_RETAINED_DA_PROTOCOLS,
  DA_TRANSPORT_LIMITS,
} from "@al-ft/midgard-core/da-transport";
import {
  type DaProtocolHost,
  serveDaBlobById,
  serveDaManifestByHeader,
} from "@al-ft/midgard-da/blob-net";
import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import type { Connection, Stream } from "@libp2p/interface";
import { peerIdFromPrivateKey } from "@libp2p/peer-id";
import { ping } from "@libp2p/ping";
import { tcp } from "@libp2p/tcp";
import { createLibp2p, type Libp2pOptions } from "libp2p";

import type { PublicRetainedDaConfig } from "../../config.committee-config.js";
import {
  AsyncPermitPool,
  PublicRetainedDaOverloadError,
} from "../../public-retained-da-permits.js";
import type { PublicRetainedDaStore as ReadOnlyStore } from "../../store/public-retained-da.js";
type PublicRetainedDaStore = Pick<
  ReadOnlyStore,
  "getBlockManifest" | "isHeldBlob"
>;
type PublicRetainedDaPrivateKey = NonNullable<Libp2pOptions["privateKey"]>;

type PublicRetainedDaRuntimeNode = {
  start(): Promise<void> | void;
  stop(): Promise<void> | void;
  handle(
    protocol: string,
    handler: (stream: unknown, connection: unknown) => Promise<void> | void,
    options?: {
      readonly maxInboundStreams?: number;
      readonly maxOutboundStreams?: number;
      readonly runOnLimitedConnection?: boolean;
    },
  ): Promise<void> | void;
  unhandle(protocol: string): Promise<void> | void;
  getProtocols?(): readonly string[];
  getMultiaddrs?(): readonly { toString(): string }[];
};

export type PublicRetainedDaLibp2pFactory = (
  options: Libp2pOptions,
) => Promise<PublicRetainedDaRuntimeNode>;

export type PublicRetainedDaListenerOptions = {
  readonly deploymentFingerprint: string;
  readonly config: PublicRetainedDaConfig;
  readonly store: PublicRetainedDaStore;
  /** The committee member's blob files, which the listener only reads. */
  readonly blobs: Pick<DaBlobStore, "read">;
  readonly privateKey: PublicRetainedDaPrivateKey;
  readonly libp2pFactory?: PublicRetainedDaLibp2pFactory;
  /**
   * How long a request at a full permit pool waits for a permit before it is
   * refused as overloaded. Defaults to a quarter of the request deadline,
   * capped at {@link PUBLIC_RETAINED_DA_ADMISSION_WAIT_MS}.
   */
  readonly admissionWaitMs?: number;
  readonly nowMs?: () => number;
};

/** Ceiling of the default admission wait at a full permit pool. */
export const PUBLIC_RETAINED_DA_ADMISSION_WAIT_MS = 1_000;

/** What the listener reports to its process's readiness probe. */
export type PublicRetainedDaListenerStatus = {
  readonly bound: boolean;
  readonly lastServedOkAtMs?: number;
  /** The last request that failed for a reason other than overload. */
  readonly lastServedErrorAtMs?: number;
  readonly lastServedError?: string;
};

/**
 * A separate, inbound-only Noise-authenticated process profile for retained
 * public data. It does not reuse the committee node's connection gater,
 * identity, gossip, mutation, signing, or attestation handlers. It serves `manifest-by-header` and `blob-by-id`
 * for the blocks the member holds.
 */
export class PublicRetainedDaListener {
  readonly protocols: readonly string[];

  private readonly deploymentFingerprint: string;
  private readonly store: PublicRetainedDaStore;
  private readonly blobs: Pick<DaBlobStore, "read">;
  private readonly globalPermits: AsyncPermitPool;
  private readonly peerPermits = new Map<string, AsyncPermitPool>();
  private readonly config: PublicRetainedDaConfig;
  private readonly libp2pFactory: PublicRetainedDaLibp2pFactory;
  private readonly admissionWaitMs: number;
  private readonly nowMs: () => number;
  private node?: PublicRetainedDaRuntimeNode;
  private started = false;
  private lastServedOkAtMs?: number;
  private lastServedErrorAtMs?: number;
  private lastServedError?: string;

  constructor(options: PublicRetainedDaListenerOptions) {
    if (
      peerIdFromPrivateKey(options.privateKey).toString() !==
      options.config.peerId
    ) {
      throw new Error(
        "public retained DA private key does not match configured peer id",
      );
    }
    this.config = options.config;
    this.deploymentFingerprint = options.deploymentFingerprint;
    this.store = options.store;
    this.blobs = options.blobs;
    this.protocols = Object.freeze(
      DA_PUBLIC_RETAINED_DA_PROTOCOLS.map((protocol) =>
        daBlobProtocolId(options.deploymentFingerprint, protocol),
      ),
    );
    this.admissionWaitMs =
      options.admissionWaitMs ??
      Math.min(
        PUBLIC_RETAINED_DA_ADMISSION_WAIT_MS,
        Math.floor(options.config.limits.requestTimeoutMs / 4),
      );
    this.nowMs = options.nowMs ?? Date.now;
    this.globalPermits = new AsyncPermitPool(
      options.config.limits.maxInflightRequests,
      this.admissionWaitMs,
    );
    this.libp2pFactory =
      options.libp2pFactory ?? defaultPublicRetainedDaFactory;
    this.privateKey = options.privateKey;
  }

  private readonly privateKey: PublicRetainedDaPrivateKey;

  isStarted(): boolean {
    return this.started;
  }

  /** Bound listener addresses, including the OS-selected port after startup. */
  getMultiaddrs(): readonly string[] {
    return (
      this.node?.getMultiaddrs?.().map((address) => address.toString()) ?? []
    );
  }

  status(): PublicRetainedDaListenerStatus {
    return {
      bound: this.started && this.getMultiaddrs().length > 0,
      ...(this.lastServedOkAtMs === undefined
        ? {}
        : { lastServedOkAtMs: this.lastServedOkAtMs }),
      ...(this.lastServedErrorAtMs === undefined
        ? {}
        : {
            lastServedErrorAtMs: this.lastServedErrorAtMs,
            ...(this.lastServedError === undefined
              ? {}
              : { lastServedError: this.lastServedError }),
          }),
    };
  }

  /** Test-only diagnostic: idle peer keys must not survive public request churn. */
  getActivePeerPermitCountForTest(): number {
    return this.peerPermits.size;
  }

  async start(): Promise<void> {
    if (this.started) return;
    const node = await this.libp2pFactory({
      start: false,
      privateKey: this.privateKey,
      addresses: {
        listen: [...this.config.listenMultiaddrs],
        announce: [...this.config.announceMultiaddrs],
      },
      transports: [tcp()],
      connectionEncrypters: [noise()],
      streamMuxers: [
        yamux({
          // Ping permits two inbound streams for asynchronous close/open
          // ordering. DA admission remains independently bounded below.
          maxInboundStreams: this.config.limits.maxStreamsPerPeer + 2,
          maxOutboundStreams: 1,
          maxMessageSize: DA_TRANSPORT_LIMITS.maxChunkBytes,
        }),
      ],
      services: { ping: ping() },
      // Public input is accepted only after Noise authentication; outbound and
      // relayed paths are denied because this is a read-only listener.
      connectionGater: {
        denyDialPeer: () => true,
        denyDialMultiaddr: () => true,
        denyOutboundConnection: () => true,
        denyOutboundEncryptedConnection: () => true,
        denyOutboundUpgradedConnection: () => true,
        denyInboundRelayReservation: () => true,
        denyInboundRelayedConnection: () => true,
        denyOutboundRelayedConnection: () => true,
      },
    });
    this.node = node;
    const host: DaProtocolHost = {
      handle: async (protocols, handler) => {
        for (const protocolId of [protocols].flat()) {
          await this.handleBounded(node, protocolId, (stream, connection) =>
            handler(stream as Stream, connection as Connection),
          );
        }
      },
      unhandle: async (protocols) => {
        for (const protocolId of [protocols].flat()) {
          await node.unhandle(protocolId);
        }
      },
    };
    await serveDaManifestByHeader(host, this.deploymentFingerprint, (header) =>
      this.store.getBlockManifest(header),
    );
    // Only a blob a held block lists is served: `pending/` also holds blobs
    // no block has claimed. A file missing or no longer matching its id is
    // not served either; the member fetches it again.
    await serveDaBlobById(host, this.deploymentFingerprint, async (blobId) =>
      (await this.store.isHeldBlob(blobId))
        ? this.blobs.read(blobId)
        : undefined,
    );
    await node.start();
    this.started = true;
  }

  /**
   * Serves `protocolId` with `serve`, for a Noise-authenticated peer only,
   * under the request deadline and the global and per-peer permits, with the listener's stream limits.
   */
  private async handleBounded(
    node: PublicRetainedDaRuntimeNode,
    protocolId: string,
    serve: (stream: unknown, connection: unknown) => Promise<void> | void,
  ): Promise<void> {
    await node.handle(
      protocolId,
      async (stream, connection) => {
        const remotePeerId = (
          connection as {
            readonly remotePeer?: { toString(): string };
          }
        ).remotePeer?.toString();
        const typedStream = stream as Stream;
        if (remotePeerId === undefined || remotePeerId.length === 0) {
          typedStream.abort?.(
            new Error("public retained DA requires a Noise-authenticated peer"),
          );
          return;
        }
        try {
          await this.runBounded(remotePeerId, typedStream, () =>
            serve(stream, connection),
          );
          this.lastServedOkAtMs = this.nowMs();
        } catch (cause) {
          if (!(cause instanceof PublicRetainedDaOverloadError)) {
            this.lastServedErrorAtMs = this.nowMs();
            this.lastServedError =
              cause instanceof Error ? cause.message : String(cause);
          }
          if (cause instanceof PublicRetainedDaOverloadError) {
            // A rejected admission must tear down the public stream rather
            // than leaving an unconsumed peer-side writer alive. Deadlines
            // already abort their stream through withDaRequestDeadline.
            typedStream.abort?.(cause);
            await typedStream.close?.();
          }
          throw cause;
        }
      },
      {
        maxInboundStreams: this.config.limits.maxStreamsPerPeer,
        maxOutboundStreams: 0,
        runOnLimitedConnection: false,
      },
    );
  }

  async stop(): Promise<void> {
    const node = this.node;
    if (node === undefined) return;
    const failures: unknown[] = [];
    for (const protocolId of this.protocols) {
      try {
        await node.unhandle(protocolId);
      } catch (error) {
        failures.push(error);
      }
    }
    try {
      await node.stop();
    } catch (error) {
      failures.push(error);
    } finally {
      this.peerPermits.clear();
      this.node = undefined;
      this.started = false;
    }
    if (failures.length > 0) {
      throw new AggregateError(
        failures,
        "public retained DA listener shutdown failed",
      );
    }
  }

  private async runBounded(
    remotePeerId: string,
    stream: Stream,
    serve: () => Promise<void> | void,
  ): Promise<void> {
    const execute = async (): Promise<void> =>
      withDaRequestDeadline({
        timeoutMs: this.config.limits.requestTimeoutMs,
        open: async () => stream,
        run: async () => serve(),
        abort: (openedStream, error) => openedStream.abort?.(error),
      });
    await this.globalPermits.run(async () => {
      // Global admission happens before allocating peer state, bounding the
      // map to actively admitted public work even under Sybil churn.
      const peerPermits =
        this.peerPermits.get(remotePeerId) ??
        new AsyncPermitPool(
          Math.min(
            this.config.limits.maxStreamsPerPeer,
            this.config.limits.maxInflightRequestsPerPeer,
          ),
          this.admissionWaitMs,
        );
      this.peerPermits.set(remotePeerId, peerPermits);
      try {
        await peerPermits.run(execute);
      } finally {
        if (
          peerPermits.isIdle &&
          this.peerPermits.get(remotePeerId) === peerPermits
        ) {
          this.peerPermits.delete(remotePeerId);
        }
      }
    });
  }
}

const defaultPublicRetainedDaFactory: PublicRetainedDaLibp2pFactory = async (
  options,
): Promise<PublicRetainedDaRuntimeNode> =>
  createLibp2p(options) as Promise<PublicRetainedDaRuntimeNode>;
