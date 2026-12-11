import { timingSafeEqual } from "node:crypto";

import {
  computeBinarySha256,
  defaultNativeMpfOwnerBinaryPath,
  type NativeChildRpc,
  setChildRoot,
  startNativeChild,
} from "./child-rpc.js";
import { toBufferView } from "./codec.js";
import {
  type AdoptRootOptions,
  type AdoptRootResult,
  classifyNativeMpfError,
  decodeEpochPromoted,
  decodeEpochPruned,
  decodeMetaBool,
  decodeMetaGet,
  decodeMetaListRetainedRoots,
  decodeMetaStoreStats,
  decodeNodesRead,
  decodeRootAdopted,
  decodeRootRewound,
  decodeRootsRetained,
  decodeUtxoCountResult,
  decodeUtxoGetMany,
  decodeWitnessProof,
  encodeAdoptRoot,
  encodeMetaGet,
  encodeMetaHasRoot,
  encodeMetaListRetainedRoots,
  encodeMetaSet,
  encodeMetaStoreStats,
  encodePromoteEpoch,
  encodeProveWitness,
  encodePruneBeforeEpoch,
  encodeReadNodes,
  encodeRetainRoots,
  encodeRewindToRoot,
  encodeUtxoDeleteMany,
  encodeUtxoGetMany,
  encodeUtxoPutMany,
  type NativeKvStoreStats,
  type PromoteEpochResult,
  type PruneBeforeEpochResult,
  type RetainRootsResult,
  type RewindToRootOptions,
  type RewindToRootResult,
} from "./kv-payloads.js";
import {
  readCgroupMemoryBudget,
  resolveNativeMpfReplicaNodeCacheBytes,
} from "./memory-budget.js";
import {
  assertNativeMpfGenerationHandle,
  assertNativeMpfHashHex,
  HASH_BYTES,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  type NativeMpfApplyResult,
  type NativeMpfGenerationHandle,
  type NativeMpfOwnerClient,
  type NativeMpfOwnerDiagnostics,
  NativeMpfRpcKind,
  type NativeMpfWitnessMode,
  type NativeMpfWitnessResult,
} from "./protocol.js";
import {
  decodeDiagnostics,
  encodeScratchRootRequest,
  requestScratchRoot,
} from "./rpc-payloads.js";
import type { NodeHash, StoredNode } from "./types.js";

const EMPTY_BUFFER = Buffer.alloc(0);

const readSafeU64 = (buf: Buffer, offset: number, field: string): number => {
  const value = buf.readBigUInt64LE(offset);
  if (value > BigInt(Number.MAX_SAFE_INTEGER)) {
    throw new Error(`Native MPF ${field} exceeds safe integer`);
  }
  return Number(value);
};

const decodeAppliedResponse = (
  payload: Buffer,
  handle: NativeMpfGenerationHandle,
): NativeMpfApplyResult => {
  if (
    payload.byteLength < 84 + 16 ||
    !timingSafeEqual(payload.subarray(0, 16), handle.generationId)
  ) {
    throw new Error("Native MPF Applied payload header is invalid");
  }
  const eventCount = payload.readUInt32LE(80);
  const expectedBytes = 84 + eventCount * HASH_BYTES + 16;
  if (payload.byteLength !== expectedBytes) {
    throw new Error("Native MPF Applied payload length is invalid");
  }
  const candidateRoot = payload.subarray(16, 48).toString("hex");
  const eventLogDigest = payload.subarray(48, 80).toString("hex");
  const eventRoots: string[] = new Array(eventCount);
  for (let i = 0; i < eventCount; i += 1) {
    const start = 84 + i * HASH_BYTES;
    eventRoots[i] = payload.subarray(start, start + HASH_BYTES).toString("hex");
  }
  const timingOffset = 84 + eventCount * HASH_BYTES;
  const proofArenaDurationNs = readSafeU64(
    payload,
    timingOffset,
    "proofArenaDurationNs",
  );
  const mutationDurationNs = readSafeU64(
    payload,
    timingOffset + 8,
    "mutationDurationNs",
  );
  return {
    handle,
    candidateRoot,
    eventRoots,
    eventLogDigest,
    proofArenaDurationNs,
    mutationDurationNs,
  };
};

export type NativeKvClientOptions = {
  readonly dbPath: string;
  readonly binaryPath?: string;
  readonly binarySha256?: string;
  readonly skipBinaryHashCheck?: boolean;
  readonly nodeCacheBytes?: number;
  readonly maxFrameBytes?: number;
  readonly requestTimeoutMs?: number;
  readonly applyTimeoutMs?: number;
  readonly promotionTimeoutMs?: number;
  /** Optional initial root to ensure on startup (if omitted, uses persisted root). */
  readonly initialRoot?: NodeHash;
  readonly onChildSpawnForTests?: (pid: number) => void;
};

/**
 * Direct RPC client to a KV-backed `architecture-g-owner --rpc --db <dir>`
 * process. Performs cold node reads, Epoch GC promotions, rewinds, pruning,
 * witness generation, UTxO storage, and metadata ops inside the Rust process
 * with zero `NeedNodes`/`ProvideNodes`/`PromotionChunk` round-trips.
 */
export class NativeKvClient implements NativeMpfOwnerClient {
  private readonly applyTimeoutMs: number;
  private readonly promotionTimeoutMs: number;

  private constructor(
    public readonly rpc: NativeChildRpc,
    public readonly dbPath: string,
    public readonly binarySha256: string,
    applyTimeoutMs: number,
    promotionTimeoutMs: number,
  ) {
    this.applyTimeoutMs = applyTimeoutMs;
    this.promotionTimeoutMs = promotionTimeoutMs;
  }

  public static async open(
    options: NativeKvClientOptions,
  ): Promise<NativeKvClient> {
    const binaryPath = options.binaryPath ?? defaultNativeMpfOwnerBinaryPath();
    const computedNow = options.binarySha256 === undefined;
    const binarySha256 =
      options.binarySha256 ?? (await computeBinarySha256(binaryPath));
    const nodeCacheBytes =
      options.nodeCacheBytes ??
      resolveNativeMpfReplicaNodeCacheBytes({
        cgroup: await readCgroupMemoryBudget(),
      });
    const maxFrameBytes =
      options.maxFrameBytes ?? NATIVE_MPF_OWNER_DEFAULT_CAPS.maxFrameBytes;
    const requestTimeoutMs =
      options.requestTimeoutMs ??
      NATIVE_MPF_OWNER_DEFAULT_CAPS.requestTimeoutMs;
    const applyTimeoutMs =
      options.applyTimeoutMs ?? NATIVE_MPF_OWNER_DEFAULT_CAPS.applyTimeoutMs;
    const promotionTimeoutMs =
      options.promotionTimeoutMs ??
      NATIVE_MPF_OWNER_DEFAULT_CAPS.promotionTimeoutMs;

    const rpc = await startNativeChild({
      options: {
        binaryPath,
        binarySha256,
        skipBinaryHashCheck: options.skipBinaryHashCheck ?? computedNow,
        maxFrameBytes,
        requestTimeoutMs,
        nodeCacheBytes,
        dbPath: options.dbPath,
        ...(options.onChildSpawnForTests === undefined
          ? {}
          : { onChildSpawnForTests: options.onChildSpawnForTests }),
      },
      ...(options.initialRoot === undefined
        ? {}
        : { root: options.initialRoot }),
    });
    return new NativeKvClient(
      rpc,
      options.dbPath,
      binarySha256,
      applyTimeoutMs,
      promotionTimeoutMs,
    );
  }

  public get isClosed(): boolean {
    return this.rpc.isClosed;
  }

  public async setRoot(root: NodeHash): Promise<void> {
    assertNativeMpfHashHex(root, "root");
    try {
      await setChildRoot(this.rpc, root);
    } catch (error) {
      throw classifyNativeMpfError(error, root);
    }
  }

  public async fork(baseRoot: NodeHash): Promise<NativeMpfGenerationHandle> {
    assertNativeMpfHashHex(baseRoot, "baseRoot");
    const response = await this.rpc.request(
      NativeMpfRpcKind.Fork,
      Buffer.from(baseRoot, "hex"),
      NativeMpfRpcKind.Forked,
    );
    const payload = toBufferView(response.payload);
    if (
      payload.byteLength !== 48 ||
      payload.subarray(16).toString("hex") !== baseRoot
    ) {
      throw new Error("Native MPF Forked payload is invalid");
    }
    return {
      ownerEpoch: Buffer.from(this.rpc.epoch),
      generationId: Buffer.from(payload.subarray(0, 16)),
      baseRoot,
    };
  }

  private async runApply(
    kind: NativeMpfRpcKind.ApplyEvents | NativeMpfRpcKind.ApplyIncremental,
    handle: NativeMpfGenerationHandle,
    eventLog: Uint8Array,
  ): Promise<NativeMpfApplyResult> {
    assertNativeMpfGenerationHandle(handle);
    const logBuf = toBufferView(eventLog);
    const reqPayload = Buffer.allocUnsafe(16 + logBuf.byteLength);
    Buffer.from(handle.generationId).copy(reqPayload, 0);
    logBuf.copy(reqPayload, 16);
    try {
      const response = await this.rpc.request(
        kind,
        reqPayload,
        NativeMpfRpcKind.Applied,
        false,
        this.applyTimeoutMs,
      );
      return decodeAppliedResponse(toBufferView(response.payload), handle);
    } catch (error) {
      throw classifyNativeMpfError(error);
    }
  }

  public applyEvents(
    handle: NativeMpfGenerationHandle,
    eventLog: Uint8Array,
  ): Promise<NativeMpfApplyResult> {
    return this.runApply(NativeMpfRpcKind.ApplyEvents, handle, eventLog);
  }

  public applyIncremental(
    handle: NativeMpfGenerationHandle,
    eventLog: Uint8Array,
  ): Promise<NativeMpfApplyResult> {
    return this.runApply(NativeMpfRpcKind.ApplyIncremental, handle, eventLog);
  }

  public async discard(handle: NativeMpfGenerationHandle): Promise<void> {
    assertNativeMpfGenerationHandle(handle);
    await this.rpc.request(
      NativeMpfRpcKind.Discard,
      handle.generationId,
      NativeMpfRpcKind.Discarded,
    );
  }

  public async promoteEpoch(
    handle: NativeMpfGenerationHandle,
    requestedEpoch = 0,
  ): Promise<PromoteEpochResult> {
    assertNativeMpfGenerationHandle(handle);
    const response = await this.rpc.request(
      NativeMpfRpcKind.PromoteEpoch,
      encodePromoteEpoch(handle.generationId, requestedEpoch),
      NativeMpfRpcKind.EpochPromoted,
      false,
      this.promotionTimeoutMs,
    );
    return decodeEpochPromoted(response.payload);
  }

  public async rewindToRoot(
    options: RewindToRootOptions,
  ): Promise<RewindToRootResult> {
    try {
      const response = await this.rpc.request(
        NativeMpfRpcKind.RewindToRoot,
        encodeRewindToRoot(options),
        NativeMpfRpcKind.RootRewound,
        false,
        this.promotionTimeoutMs,
      );
      return decodeRootRewound(response.payload);
    } catch (error) {
      throw classifyNativeMpfError(error, options.targetRoot);
    }
  }

  public async pruneBeforeEpoch(
    minRetainedEpoch: number,
  ): Promise<PruneBeforeEpochResult> {
    const response = await this.rpc.request(
      NativeMpfRpcKind.PruneBeforeEpoch,
      encodePruneBeforeEpoch(minRetainedEpoch),
      NativeMpfRpcKind.EpochPruned,
      false,
      this.promotionTimeoutMs,
    );
    return decodeEpochPruned(response.payload);
  }

  public async retainRoots(
    roots: Iterable<NodeHash>,
  ): Promise<RetainRootsResult> {
    const response = await this.rpc.request(
      NativeMpfRpcKind.RetainRoots,
      encodeRetainRoots(roots),
      NativeMpfRpcKind.RootsRetained,
      false,
      this.promotionTimeoutMs,
    );
    return decodeRootsRetained(response.payload);
  }

  public async proveWitness(
    root: NodeHash,
    key: Uint8Array,
    mode: NativeMpfWitnessMode = "auto",
  ): Promise<NativeMpfWitnessResult> {
    try {
      const response = await this.rpc.request(
        NativeMpfRpcKind.ProveWitness,
        encodeProveWitness(root, key, mode),
        NativeMpfRpcKind.WitnessProof,
      );
      return decodeWitnessProof(response.payload);
    } catch (error) {
      throw classifyNativeMpfError(error, root);
    }
  }

  public async readNodes(
    hashes: readonly NodeHash[],
  ): Promise<(StoredNode | undefined)[]> {
    if (hashes.length === 0) return [];
    const response = await this.rpc.request(
      NativeMpfRpcKind.ReadNodes,
      encodeReadNodes(hashes),
      NativeMpfRpcKind.NodesRead,
    );
    return decodeNodesRead(response.payload, hashes);
  }

  public async adoptRoot(options: AdoptRootOptions): Promise<AdoptRootResult> {
    const response = await this.rpc.request(
      NativeMpfRpcKind.AdoptRoot,
      encodeAdoptRoot(options),
      NativeMpfRpcKind.RootAdopted,
      false,
      this.promotionTimeoutMs,
    );
    return decodeRootAdopted(response.payload);
  }

  public async getUtxos(
    keys: readonly Uint8Array[],
  ): Promise<(Buffer | undefined)[]> {
    if (keys.length === 0) return [];
    const response = await this.rpc.request(
      NativeMpfRpcKind.UtxoOp,
      encodeUtxoGetMany(keys),
      NativeMpfRpcKind.UtxoResult,
    );
    return decodeUtxoGetMany(response.payload, keys.length);
  }

  public async putUtxos(
    entries: readonly (readonly [Uint8Array, Uint8Array])[],
  ): Promise<number> {
    if (entries.length === 0) return 0;
    const response = await this.rpc.request(
      NativeMpfRpcKind.UtxoOp,
      encodeUtxoPutMany(entries),
      NativeMpfRpcKind.UtxoResult,
    );
    return decodeUtxoCountResult(response.payload);
  }

  public async deleteUtxos(keys: readonly Uint8Array[]): Promise<number> {
    if (keys.length === 0) return 0;
    const response = await this.rpc.request(
      NativeMpfRpcKind.UtxoOp,
      encodeUtxoDeleteMany(keys),
      NativeMpfRpcKind.UtxoResult,
    );
    return decodeUtxoCountResult(response.payload);
  }

  public async getMeta(key: Uint8Array | string): Promise<Buffer | undefined> {
    const response = await this.rpc.request(
      NativeMpfRpcKind.MetaOp,
      encodeMetaGet(key),
      NativeMpfRpcKind.MetaResult,
    );
    return decodeMetaGet(response.payload);
  }

  public async setMeta(
    key: Uint8Array | string,
    value: Uint8Array,
  ): Promise<void> {
    await this.rpc.request(
      NativeMpfRpcKind.MetaOp,
      encodeMetaSet(key, value),
      NativeMpfRpcKind.MetaResult,
    );
  }

  public async hasRoot(root: NodeHash): Promise<boolean> {
    const response = await this.rpc.request(
      NativeMpfRpcKind.MetaOp,
      encodeMetaHasRoot(root),
      NativeMpfRpcKind.MetaResult,
    );
    return decodeMetaBool(response.payload);
  }

  public async listRetainedRoots(): Promise<NodeHash[]> {
    const response = await this.rpc.request(
      NativeMpfRpcKind.MetaOp,
      encodeMetaListRetainedRoots(),
      NativeMpfRpcKind.MetaResult,
    );
    return decodeMetaListRetainedRoots(response.payload);
  }

  public async storeStats(): Promise<NativeKvStoreStats> {
    const response = await this.rpc.request(
      NativeMpfRpcKind.MetaOp,
      encodeMetaStoreStats(),
      NativeMpfRpcKind.MetaResult,
    );
    return decodeMetaStoreStats(response.payload);
  }

  public async diagnostics(): Promise<NativeMpfOwnerDiagnostics> {
    const response = await this.rpc.request(
      NativeMpfRpcKind.Diagnostics,
      EMPTY_BUFFER,
      NativeMpfRpcKind.DiagnosticsResult,
    );
    return {
      ownerEpoch: Buffer.from(this.rpc.epoch),
      ...decodeDiagnostics(response.payload),
      childRestarts: 0,
    };
  }

  public async buildScratchRoot(
    entries: readonly { readonly key: Buffer; readonly value: Buffer }[],
  ): Promise<NodeHash> {
    return await requestScratchRoot(
      this.rpc,
      encodeScratchRootRequest(entries),
    );
  }

  public close(): Promise<void> {
    return this.rpc.close();
  }
}
