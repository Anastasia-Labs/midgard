import {
  computeDaSha256Hash,
  daDeploymentFingerprintFromHex,
  DaRequestResponseProtocol,
  decodeDaMetadataByHeaderResponseCbor,
  decodeDaPayloadByHeaderResponseCbor,
  decodeDaPayloadChunkResponseCbor,
  encodeDaPayloadByHeaderRequestCbor,
  encodeDaPayloadChunkRequestCbor,
} from "@al-ft/midgard-core/da-transport";

import type { Libp2pDaTransportLimits } from "../../config.js";
import { hexToBytes } from "../../utils/hex.js";
import type {
  DaPayloadCandidate,
  DaPayloadCandidatesResult,
  DaPayloadFetchFailure,
  DaPayloadFetchFailureStatus,
  DaPayloadSource,
} from "../source.js";
import { DaLibp2pNode } from "./DaLibp2pNode.js";
import type { DaPeerRegistryEntry } from "./DaPeerRegistry.js";
import { createDaProtocolAllowlist } from "./DaProtocols.js";
import {
  type DaLibp2pPayloadSourceOptions,
  dedupePeers,
} from "./payload-source.da-libp2p-payload-source-options.js";

export class DaLibp2pPayloadSource implements DaPayloadSource {
  private readonly deploymentFingerprint: Buffer;
  private readonly node: DaLibp2pNode;
  private readonly limits: Libp2pDaTransportLimits;
  private readonly peers: readonly DaPeerRegistryEntry[];
  private readonly protocolIds: ReturnType<typeof createDaProtocolAllowlist>;

  constructor(options: DaLibp2pPayloadSourceOptions) {
    this.deploymentFingerprint = daDeploymentFingerprintFromHex(
      options.deploymentFingerprint,
    );
    this.node = options.node;
    this.limits = options.limits;
    this.peers =
      options.peers ??
      dedupePeers([
        ...options.registry.peersForRole("retrieval"),
        ...options.registry.entries().filter((peer) => peer.bootstrap),
        ...options.registry.peersForRole("committee"),
      ]);
    this.protocolIds = createDaProtocolAllowlist(options.deploymentFingerprint);
  }

  async fetchPayloadCandidates(
    headerHashHex: string,
  ): Promise<DaPayloadCandidatesResult> {
    const headerHash = hexToBytes(headerHashHex, "header_hash", 28);
    const metadataRequest = encodeDaPayloadByHeaderRequestCbor({
      deploymentFingerprint: this.deploymentFingerprint,
      headerHash,
      acceptedPayloadHashes: null,
      maxInlineBytes: 0,
    });
    const probes = await Promise.all(
      this.peers.map(async (peer) => {
        try {
          const metadata = decodeDaMetadataByHeaderResponseCbor(
            await this.node.request({
              peer,
              protocolId: this.protocolId(
                DaRequestResponseProtocol.metadataByHeader,
              ),
              timeoutMs: this.limits.requestTimeoutMs,
              payload: metadataRequest,
            }),
          );
          return { ok: true as const, peer, metadata };
        } catch (error) {
          return { ok: false as const, peer, error };
        }
      }),
    );
    const attemptsByIndex: Array<
      DaPayloadFetchFailure["attempts"][number] | undefined
    > = new Array(this.peers.length);
    const recordAttempt = (
      index: number,
      sourcePeerId: string,
      status: DaPayloadFetchFailure["attempts"][number]["status"],
      detail: string,
    ): void => {
      attemptsByIndex[index] = { sourcePeerId, status, detail };
    };
    const groups = new Map<
      string,
      Array<{
        readonly index: number;
        readonly peer: DaPeerRegistryEntry;
        readonly payloadHash: Buffer;
        readonly metadata: ReturnType<
          typeof decodeDaMetadataByHeaderResponseCbor
        >;
      }>
    >();
    for (let index = 0; index < probes.length; index += 1) {
      const probe = probes[index]!;
      if (!probe.ok) {
        recordAttempt(
          index,
          probe.peer.peerId,
          statusFromError(probe.error),
          probe.error instanceof Error
            ? probe.error.message
            : String(probe.error),
        );
        continue;
      }
      const { peer, metadata } = probe;
      switch (metadata.status) {
        case "not_found":
          recordAttempt(index, peer.peerId, "not_found", "payload not found");
          break;
        case "conflict":
          recordAttempt(
            index,
            peer.peerId,
            "conflict",
            "peer reported payload conflict",
          );
          break;
        case "rejected":
          recordAttempt(
            index,
            peer.peerId,
            "invalid_content",
            "peer rejected metadata request",
          );
          break;
        case "found": {
          if (
            metadata.payloadSchemaVersion !== 1 ||
            metadata.payloadHash === null
          ) {
            recordAttempt(
              index,
              peer.peerId,
              "invalid_content",
              "payload metadata is missing canonical V1 schema binding",
            );
            break;
          }
          const hashHex = metadata.payloadHash.toString("hex");
          const entry = {
            index,
            peer,
            payloadHash: metadata.payloadHash,
            metadata,
          };
          const group = groups.get(hashHex);
          if (group === undefined) {
            groups.set(hashHex, [entry]);
          } else {
            group.push(entry);
          }
          break;
        }
      }
    }
    const candidates: DaPayloadCandidate[] = [];
    await Promise.all(
      [...groups.values()].map(async (group) => {
        for (const entry of group) {
          try {
            const candidate = await this.fetchPayloadFromPeer(
              entry.peer,
              headerHash,
              entry.payloadHash,
              entry.metadata,
            );
            if (candidate === undefined) {
              recordAttempt(
                entry.index,
                entry.peer.peerId,
                "not_found",
                "payload not found",
              );
              continue;
            }
            candidates.push(candidate);
            return;
          } catch (error) {
            recordAttempt(
              entry.index,
              entry.peer.peerId,
              statusFromError(error),
              error instanceof Error ? error.message : String(error),
            );
          }
        }
      }),
    );
    const attempts = attemptsByIndex.filter(
      (attempt): attempt is NonNullable<typeof attempt> =>
        attempt !== undefined,
    );
    return candidates.length > 0
      ? { ok: true, candidates, attempts }
      : { ok: false, attempts };
  }

  private async fetchPayloadFromPeer(
    peer: DaPeerRegistryEntry,
    headerHash: Buffer,
    expectedPayloadHash: Buffer,
    metadata: ReturnType<typeof decodeDaMetadataByHeaderResponseCbor>,
  ): Promise<DaPayloadCandidate | undefined> {
    const byHeaderResponse = decodeDaPayloadByHeaderResponseCbor(
      await this.node.request({
        peer,
        protocolId: this.protocolId(DaRequestResponseProtocol.payloadByHeader),
        timeoutMs: this.limits.requestTimeoutMs,
        payload: encodeDaPayloadByHeaderRequestCbor({
          deploymentFingerprint: this.deploymentFingerprint,
          headerHash,
          acceptedPayloadHashes: null,
          maxInlineBytes: this.limits.maxInlineResponseBytes,
        }),
      }),
    );
    switch (byHeaderResponse.status) {
      case "found_inline": {
        if (
          byHeaderResponse.payloadHash === null ||
          byHeaderResponse.payloadBytes === null
        ) {
          throw new InvalidDaPayloadSourceResponseError(
            "inline payload response is missing payload bytes",
          );
        }
        if (!byHeaderResponse.payloadHash.equals(expectedPayloadHash)) {
          throw new InvalidDaPayloadSourceResponseError(
            "payload hash does not match metadata",
          );
        }
        const payloadCbor = byHeaderResponse.payloadBytes;
        assertPayloadHash(payloadCbor, expectedPayloadHash);
        return {
          sourcePeerId: peer.peerId,
          payloadCbor,
          payloadSchemaVersion: 1,
          metadata,
        };
      }
      case "found_chunked": {
        if (
          byHeaderResponse.payloadHash === null ||
          byHeaderResponse.chunkManifest === null
        ) {
          throw new InvalidDaPayloadSourceResponseError(
            "chunked payload response is missing chunk manifest",
          );
        }
        if (!byHeaderResponse.payloadHash.equals(expectedPayloadHash)) {
          throw new InvalidDaPayloadSourceResponseError(
            "payload hash does not match metadata",
          );
        }
        const payloadCbor = await this.fetchPayloadChunks(
          peer,
          headerHash,
          expectedPayloadHash,
          byHeaderResponse.chunkManifest.chunkHashes,
        );
        if (payloadCbor.length !== byHeaderResponse.chunkManifest.totalBytes) {
          throw new InvalidDaPayloadSourceResponseError(
            "chunked payload total size does not match manifest",
          );
        }
        assertPayloadHash(payloadCbor, expectedPayloadHash);
        return {
          sourcePeerId: peer.peerId,
          payloadCbor,
          payloadSchemaVersion: 1,
          metadata,
        };
      }
      case "not_found":
        return undefined;
      case "conflict":
        throw new DaPayloadSourcePeerStatusError(
          "conflict",
          byHeaderResponse.reasonCode ?? "peer reported payload conflict",
        );
      case "rejected":
        throw new DaPayloadSourcePeerStatusError(
          "rejected",
          byHeaderResponse.reasonCode ?? "peer rejected payload request",
        );
    }
  }

  private async fetchPayloadChunks(
    peer: DaPeerRegistryEntry,
    headerHash: Buffer,
    payloadHash: Buffer,
    chunkHashes: readonly Buffer[],
  ): Promise<Buffer> {
    if (chunkHashes.length === 0) return Buffer.alloc(0);
    const chunks = new Array<Buffer>(chunkHashes.length);
    const concurrency = Math.max(
      1,
      Math.min(4, this.limits.maxStreamsPerPeer, chunkHashes.length),
    );
    let nextIndex = 0;
    let aborted = false;
    await Promise.all(
      Array.from({ length: concurrency }, async () => {
        while (!aborted && nextIndex < chunkHashes.length) {
          const index = nextIndex++;
          const response = decodeDaPayloadChunkResponseCbor(
            await this.node.request({
              peer,
              protocolId: this.protocolId(
                DaRequestResponseProtocol.payloadChunk,
              ),
              timeoutMs: this.limits.requestTimeoutMs,
              payload: encodeDaPayloadChunkRequestCbor({
                deploymentFingerprint: this.deploymentFingerprint,
                headerHash,
                payloadHash,
                chunkIndex: index,
              }),
            }),
          );
          if (response.status !== "found" || response.chunkBytes === null)
            throw new InvalidDaPayloadSourceResponseError(
              `payload chunk ${index.toString()} was not found`,
            );
          const chunk = response.chunkBytes;
          const expected = chunkHashes[index]!;
          assertPayloadHash(chunk, expected, "payload chunk hash mismatch");
          if (
            response.chunkHash !== null &&
            !response.chunkHash.equals(expected)
          )
            throw new InvalidDaPayloadSourceResponseError(
              "payload chunk response hash does not match manifest",
            );
          chunks[index] = chunk;
        }
      }).map((worker) =>
        worker.catch((error: unknown) => {
          aborted = true;
          throw error;
        }),
      ),
    );
    return Buffer.concat(chunks);
  }

  private protocolId(protocol: DaRequestResponseProtocol): string {
    return this.protocolIds.protocolIdByName.get(protocol)!;
  }
}

export class DaPayloadSubmitAdmission {
  readonly limit: number;
  #active = 0;
  #maxObservedActive = 0;
  readonly #waiters: Array<{
    readonly grant: () => void;
    readonly signal?: AbortSignal;
  }> = [];

  constructor(limit = 1) {
    if (!Number.isSafeInteger(limit) || limit <= 0) {
      throw new RangeError(
        "DA payload-submit admission limit must be a positive integer",
      );
    }
    this.limit = limit;
  }

  get active(): number {
    return this.#active;
  }

  get maxObservedActive(): number {
    return this.#maxObservedActive;
  }

  async run<T>(
    operation: () => Promise<T> | T,
    { signal }: { readonly signal?: AbortSignal } = {},
  ): Promise<T> {
    await this.acquire(signal);
    try {
      signal?.throwIfAborted();
      return await operation();
    } finally {
      this.release();
    }
  }

  private async acquire(signal?: AbortSignal): Promise<void> {
    signal?.throwIfAborted();
    if (this.#active < this.limit && this.#waiters.length === 0) {
      this.#active += 1;
      this.#maxObservedActive = Math.max(this.#maxObservedActive, this.#active);
      return;
    }
    await new Promise<void>((resolve, reject) => {
      const onAbort = (): void => {
        const index = this.#waiters.indexOf(waiter);
        if (index >= 0) {
          this.#waiters.splice(index, 1);
        }
        const reason = signal?.reason;
        reject(
          reason instanceof Error
            ? reason
            : new Error("DA payload admission cancelled", { cause: reason }),
        );
      };
      const waiter = {
        signal,
        grant: (): void => {
          signal?.removeEventListener("abort", onAbort);
          this.#active += 1;
          this.#maxObservedActive = Math.max(
            this.#maxObservedActive,
            this.#active,
          );
          resolve();
        },
      };
      this.#waiters.push(waiter);
      signal?.addEventListener("abort", onAbort, { once: true });
      if (signal?.aborted === true) {
        onAbort();
      }
    });
  }

  private release(): void {
    this.#active -= 1;
    while (this.#waiters.length > 0) {
      const waiter = this.#waiters.shift()!;
      if (waiter.signal?.aborted === true) {
        continue;
      }
      waiter.grant();
      break;
    }
  }
}

/** Shared by every handler map created in this process. */
export const processWideDaPayloadSubmitAdmission = new DaPayloadSubmitAdmission(
  1,
);

class InvalidDaPayloadSourceResponseError extends Error {
  constructor(message: string) {
    super(message);
    this.name = "InvalidDaPayloadSourceResponseError";
  }
}

class DaPayloadSourcePeerStatusError extends Error {
  readonly status: DaPayloadFetchFailureStatus;

  constructor(status: "rejected" | "conflict", message: string) {
    super(message);
    this.name = "DaPayloadSourcePeerStatusError";
    this.status = status;
  }
}

const assertPayloadHash = (
  payload: Buffer,
  expectedHash: Buffer,
  message = "payload hash mismatch",
): void => {
  if (!computeDaSha256Hash(payload).equals(expectedHash)) {
    throw new InvalidDaPayloadSourceResponseError(message);
  }
};

const statusFromError = (error: unknown): DaPayloadFetchFailureStatus => {
  if (error instanceof DaPayloadSourcePeerStatusError) {
    return error.status;
  }
  if (error instanceof InvalidDaPayloadSourceResponseError) {
    return "invalid_content";
  }
  if (error instanceof Error && error.name === "TimeoutError") {
    return "timeout";
  }
  return "transport_error";
};
