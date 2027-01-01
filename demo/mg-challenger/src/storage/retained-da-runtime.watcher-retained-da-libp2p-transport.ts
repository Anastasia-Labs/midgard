import {
  daRequestResponseProtocolId,
  normalizeDaDeploymentFingerprintHex,
} from "@al-ft/midgard-core/da-transport";
import {
  DaBlobRetainedDaSource,
  type RetainedDaLibp2pRequest,
  type RetainedDaLibp2pTransport,
  type RetainedDaPayloadFetchOptions,
  type RetainedDaPayloadSource,
} from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import type { WatcherPublicDaRequest } from "@al-ft/midgard-replica/da";
import {
  RetainedDaRequestPermits,
  watcherLedgerSnapshotPeers,
} from "@al-ft/midgard-replica/da";

import { type WatcherConfig } from "../runtime/config.watcher-config.js";
import { assertVerifiedWatcherDeploymentIdentity } from "../runtime/deployment-identity.verify-watcher-user-event-script-binding.js";
import { watcherDaFetchAlertSubject } from "../runtime/operations-observability.alert-book.js";
import {
  createWatcherPublicDaLibp2pTransport,
  WatcherPublicDaLibp2pTransport,
} from "./public-da-libp2p-transport.js";
import { watcherRetainedDaReadScope } from "./retained-da-runtime.read-scope.js";
import {
  type AdmittedPeer,
  type AdmittedRuntimeOptions,
  l1AvailabilitySourceByDeploymentIdentity,
  operationsByDeploymentIdentity,
  type RetainedDaTransportScope,
  WATCHER_RETAINED_DA_RUNTIME,
  type WatcherRetainedDaOperations,
  type WatcherRetainedDaRuntime,
} from "./retained-da-runtime.retained-da-request-permits.js";

class WatcherRetainedDaLibp2pTransport implements RetainedDaLibp2pTransport {
  private readonly peerById: ReadonlyMap<string, AdmittedPeer>;

  constructor(
    private readonly deploymentFingerprint: string,
    peers: readonly AdmittedPeer[],
    private readonly transport: WatcherPublicDaLibp2pTransport,
    private readonly configuredTimeoutMs: number,
    private readonly operations: WatcherRetainedDaOperations | undefined,
    private readonly admission: NonNullable<
      WatcherPublicDaRequest["admission"]
    >,
    private readonly lifetime: AbortSignal,
    private readonly acquireRequest: (
      signal: AbortSignal,
    ) => Promise<() => void>,
  ) {
    this.peerById = new Map(peers.map((peer) => [peer.peerId, peer]));
  }

  async request(args: RetainedDaLibp2pRequest): Promise<Uint8Array> {
    const peer = this.peerById.get(args.peer.peerId);
    if (peer === undefined) {
      throw new Error(
        "retained-DA request selected a peer outside the admitted public configuration",
      );
    }
    if (
      !Number.isSafeInteger(args.timeoutMs) ||
      args.timeoutMs <= 0 ||
      args.timeoutMs !== this.configuredTimeoutMs
    ) {
      throw new Error(
        "retained-DA request timeout differs from the admitted watcher configuration",
      );
    }
    const readScope = watcherRetainedDaReadScope(this.deploymentFingerprint);
    const timeoutMs = Math.min(
      this.configuredTimeoutMs,
      Math.max(
        1,
        Math.ceil(readScope?.scope.remainingMs() ?? this.configuredTimeoutMs),
      ),
    );
    const subjectDigest = watcherDaFetchAlertSubject(args.headerHash);
    const startedAtMs = Date.now().toString();
    const startedMonotonicMs = performance.now();
    const signal = AbortSignal.any([
      this.lifetime,
      args.signal,
      AbortSignal.timeout(timeoutMs),
      ...(readScope === undefined ? [] : [readScope.scope.signal]),
    ]);
    let release: (() => void) | undefined;
    try {
      release = await this.acquireRequest(signal);
      signal.throwIfAborted();
      const response = await this.transport.request({
        peerIdentity: peer.identity,
        peerId: peer.peerId,
        multiaddr: peer.multiaddr,
        protocol: args.protocol,
        protocolId: daRequestResponseProtocolId(
          this.deploymentFingerprint,
          args.protocol,
        ),
        requestCbor: args.payload,
        timeoutMs,
        signal,
        admission: this.admission,
      });
      signal.throwIfAborted();
      const completedAtMs = Date.now().toString();
      this.operations?.sink.recordDaFetch({
        subjectDigest,
        startedAtMs,
        completedAtMs,
        elapsedMs: Math.ceil(performance.now() - startedMonotonicMs).toString(),
        outcome: "succeeded",
      });
      this.operations?.daFetchAlert.set(args.headerHash, false);
      return response;
    } catch (error) {
      // A second peer supplied the same blob, or the block is complete.
      if (args.signal.aborted) throw error;
      const completedAtMs = Date.now().toString();
      try {
        this.operations?.sink.recordDaFetch({
          subjectDigest,
          startedAtMs,
          completedAtMs,
          elapsedMs: Math.ceil(
            performance.now() - startedMonotonicMs,
          ).toString(),
          outcome:
            error instanceof DOMException && error.name === "TimeoutError"
              ? "timed_out"
              : "failed",
        });
        this.operations?.daFetchAlert.set(args.headerHash, true);
      } catch (diagnosticError) {
        throw new AggregateError(
          [error, diagnosticError],
          "DA fetch and failure diagnostics failed",
          { cause: error },
        );
      }
      throw error;
    } finally {
      release?.();
    }
  }
}

export class WatcherRetainedDaSourceWithL1Fallback extends DaBlobRetainedDaSource {
  constructor(
    options: ConstructorParameters<typeof DaBlobRetainedDaSource>[0],
    private readonly l1Source: RetainedDaPayloadSource,
    private readonly lifetime?: AbortSignal,
  ) {
    super(options);
  }

  override async fetchPayloadByHeaderHash(
    headerHash: string,
    options?: RetainedDaPayloadFetchOptions,
  ) {
    const readScope = watcherRetainedDaReadScope();
    this.lifetime?.throwIfAborted();
    const result = await super.fetchPayloadByHeaderHash(headerHash, options);
    this.lifetime?.throwIfAborted();
    readScope?.scope.assertCurrent();
    if (result.ok) return result;
    const fallback = await (
      readScope?.l1Source ?? this.l1Source
    ).fetchPayloadByHeaderHash(headerHash, options);
    readScope?.scope.assertCurrent();
    this.lifetime?.throwIfAborted();
    return {
      ...fallback,
      attempts: [...result.attempts, ...fallback.attempts],
    };
  }
}

/**
 * Compiled public-DA authority for production fault-proof workflows.
 *
 * The watcher config parser admits direct public DNS TCP peers, plus ip4
 * peers on a Custom chain and a local-only stack's own loopback peers; the
 * transport dials an ip4 peer only against this admitted config. The signed
 * deployment identity supplies the protocol namespace. One source fetches across the admitted peers, preserving the manifest origin and per-peer attempts.
 */
export const createRuntimeFromAdmittedConfig = async (
  options: AdmittedRuntimeOptions,
  config: WatcherConfig,
  shared?: RetainedDaTransportScope,
): Promise<WatcherRetainedDaRuntime> => {
  assertVerifiedWatcherDeploymentIdentity(options.deploymentIdentity);
  if (config.mode !== "acceptance") {
    throw new Error(
      "production retained-DA runtime requires an admitted acceptance-mode watcher configuration",
    );
  }
  const deploymentFingerprint = normalizeDaDeploymentFingerprintHex(
    options.deploymentIdentity.hubOraclePolicyId,
  );
  if (config.targetNetwork !== options.deploymentIdentity.network) {
    throw new Error(
      "production retained-DA watcher network differs from the verified deployment",
    );
  }
  if (config.da.peers.length === 0) {
    throw new Error(
      "production retained-DA runtime requires at least one DA peer",
    );
  }
  const lifetime = new AbortController();
  const permits = new RetainedDaRequestPermits(config.da.maxConcurrency);
  const transport =
    shared === undefined
      ? await (
          options.unsafeTransportFactoryForTest ??
          createWatcherPublicDaLibp2pTransport
        )()
      : await shared.open();
  try {
    const signal =
      shared === undefined
        ? lifetime.signal
        : AbortSignal.any([lifetime.signal, shared.signal]);
    const admission = Object.freeze({
      watcherConfig: config,
      deploymentIdentity: options.deploymentIdentity,
    });
    const acquireRequest =
      shared?.acquireRequest ??
      ((signal: AbortSignal) => permits.acquire(signal));
    const adapter = new WatcherRetainedDaLibp2pTransport(
      deploymentFingerprint,
      config.da.peers,
      transport,
      config.da.requestTimeoutMs,
      operationsByDeploymentIdentity.get(options.deploymentIdentity),
      admission,
      signal,
      acquireRequest,
    );
    const l1Source = l1AvailabilitySourceByDeploymentIdentity.get(
      options.deploymentIdentity,
    );
    const sourceOptions = {
      sourceId: "watcher-public-da",
      deploymentFingerprint,
      peers: config.da.peers.map(({ peerId }) => ({ peerId })),
      transport: adapter,
      timeoutMs: config.da.requestTimeoutMs,
    };
    const sources = Object.freeze([
      l1Source === undefined
        ? new DaBlobRetainedDaSource(sourceOptions)
        : new WatcherRetainedDaSourceWithL1Fallback(
            sourceOptions,
            l1Source,
            signal,
          ),
    ]);
    let closed = false;
    return Object.freeze({
      schemaVersion: WATCHER_RETAINED_DA_RUNTIME,
      sources,
      ledgerSnapshotPeers: watcherLedgerSnapshotPeers({
        transport,
        peers: config.da.peers,
        deploymentFingerprint,
        timeoutMs: config.da.requestTimeoutMs,
        signal,
        admission,
        acquireRequest,
      }),
      close: async (): Promise<void> => {
        if (closed) return;
        closed = true;
        lifetime.abort(new Error("retained-DA runtime lease is closed"));
        if (shared === undefined) await transport.stop();
      },
    });
  } catch (cause) {
    lifetime.abort(cause);
    if (shared === undefined) await transport.stop();
    throw cause;
  }
};
