import type { NativeChildRpc } from "./child-rpc.js";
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
  HASH_BYTES,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NativeMpfRpcKind,
  type NativeMpfWitnessMode,
  type NativeMpfWitnessResult,
} from "./protocol.js";
import type { NodeHash, StoredNode } from "./types.js";

export const rpcPromoteEpoch = async (
  rpc: NativeChildRpc,
  generationId: Uint8Array,
  requestedEpoch = 0,
  timeoutMs: number = NATIVE_MPF_OWNER_DEFAULT_CAPS.promotionTimeoutMs,
  blockCount?: number,
): Promise<PromoteEpochResult> => {
  const response = await rpc.request(
    NativeMpfRpcKind.PromoteEpoch,
    encodePromoteEpoch(generationId, requestedEpoch, blockCount),
    NativeMpfRpcKind.EpochPromoted,
    false,
    timeoutMs,
  );
  return decodeEpochPromoted(response.payload);
};

export const rpcRewindToRoot = async (
  rpc: NativeChildRpc,
  options: RewindToRootOptions,
  timeoutMs: number = NATIVE_MPF_OWNER_DEFAULT_CAPS.promotionTimeoutMs,
): Promise<RewindToRootResult> => {
  try {
    const response = await rpc.request(
      NativeMpfRpcKind.RewindToRoot,
      encodeRewindToRoot(options),
      NativeMpfRpcKind.RootRewound,
      false,
      timeoutMs,
    );
    return decodeRootRewound(response.payload);
  } catch (error) {
    throw classifyNativeMpfError(error, options.targetRoot);
  }
};

export const rpcPruneBeforeEpoch = async (
  rpc: NativeChildRpc,
  minRetainedEpoch: number,
  timeoutMs: number = NATIVE_MPF_OWNER_DEFAULT_CAPS.promotionTimeoutMs,
): Promise<PruneBeforeEpochResult> => {
  const response = await rpc.request(
    NativeMpfRpcKind.PruneBeforeEpoch,
    encodePruneBeforeEpoch(minRetainedEpoch),
    NativeMpfRpcKind.EpochPruned,
    false,
    timeoutMs,
  );
  return decodeEpochPruned(response.payload);
};

export const rpcRetainRoots = async (
  rpc: NativeChildRpc,
  roots: Iterable<NodeHash>,
  timeoutMs: number = NATIVE_MPF_OWNER_DEFAULT_CAPS.promotionTimeoutMs,
): Promise<RetainRootsResult> => {
  const response = await rpc.request(
    NativeMpfRpcKind.RetainRoots,
    encodeRetainRoots(roots),
    NativeMpfRpcKind.RootsRetained,
    false,
    timeoutMs,
  );
  return decodeRootsRetained(response.payload);
};

export const rpcProveWitness = async (
  rpc: NativeChildRpc,
  root: NodeHash,
  key: Uint8Array,
  mode: NativeMpfWitnessMode = "auto",
): Promise<NativeMpfWitnessResult> => {
  try {
    const response = await rpc.request(
      NativeMpfRpcKind.ProveWitness,
      encodeProveWitness(root, key, mode),
      NativeMpfRpcKind.WitnessProof,
    );
    return decodeWitnessProof(response.payload);
  } catch (error) {
    throw classifyNativeMpfError(error, root);
  }
};

/** One flag per requested key, in request order, at the root in the payload. */
export const rpcReadMembership = async (
  rpc: NativeChildRpc,
  payload: Uint8Array,
): Promise<Uint8Array> => {
  const count = toBufferView(payload).readUInt32LE(HASH_BYTES);
  const response = await rpc.request(
    NativeMpfRpcKind.ReadMembership,
    payload,
    NativeMpfRpcKind.Membership,
  );
  const held = response.payload;
  if (held.length !== count || held.some((flag) => flag > 1)) {
    throw new Error("Native MPF membership response is invalid");
  }
  return held;
};

export const rpcReadNodes = async (
  rpc: NativeChildRpc,
  hashes: readonly NodeHash[],
): Promise<(StoredNode | undefined)[]> => {
  if (hashes.length === 0) return [];
  const response = await rpc.request(
    NativeMpfRpcKind.ReadNodes,
    encodeReadNodes(hashes),
    NativeMpfRpcKind.NodesRead,
  );
  return decodeNodesRead(response.payload, hashes);
};

export const rpcAdoptRoot = async (
  rpc: NativeChildRpc,
  options: AdoptRootOptions,
  timeoutMs: number = NATIVE_MPF_OWNER_DEFAULT_CAPS.promotionTimeoutMs,
): Promise<AdoptRootResult> => {
  const response = await rpc.request(
    NativeMpfRpcKind.AdoptRoot,
    encodeAdoptRoot(options),
    NativeMpfRpcKind.RootAdopted,
    false,
    timeoutMs,
  );
  return decodeRootAdopted(response.payload);
};

export const rpcGetUtxos = async (
  rpc: NativeChildRpc,
  keys: readonly Uint8Array[],
): Promise<(Buffer | undefined)[]> => {
  if (keys.length === 0) return [];
  const response = await rpc.request(
    NativeMpfRpcKind.UtxoOp,
    encodeUtxoGetMany(keys),
    NativeMpfRpcKind.UtxoResult,
  );
  return decodeUtxoGetMany(response.payload, keys.length);
};

export const rpcPutUtxos = async (
  rpc: NativeChildRpc,
  entries: readonly (readonly [Uint8Array, Uint8Array])[],
): Promise<number> => {
  // Split at row boundaries. The ledger's root is published only after all
  // batches succeed. Each frame includes a sub-op byte and a u32 count.
  const limit = Math.min(
    rpc.maxPayloadBytes,
    NATIVE_MPF_OWNER_DEFAULT_CAPS.maxChunkBytes,
  );
  let written = 0;
  for (let start = 0; start < entries.length; ) {
    let end = start;
    let size = 5;
    while (end < entries.length) {
      const [key, value] = entries[end]!;
      const next = size + 8 + key.byteLength + value.byteLength;
      if (next > limit && end > start) break;
      size = next;
      end++;
    }
    const response = await rpc.request(
      NativeMpfRpcKind.UtxoOp,
      encodeUtxoPutMany(entries.slice(start, end)),
      NativeMpfRpcKind.UtxoResult,
    );
    written += decodeUtxoCountResult(response.payload);
    start = end;
  }
  return written;
};

export const rpcDeleteUtxos = async (
  rpc: NativeChildRpc,
  keys: readonly Uint8Array[],
): Promise<number> => {
  if (keys.length === 0) return 0;
  const response = await rpc.request(
    NativeMpfRpcKind.UtxoOp,
    encodeUtxoDeleteMany(keys),
    NativeMpfRpcKind.UtxoResult,
  );
  return decodeUtxoCountResult(response.payload);
};

export const rpcGetMeta = async (
  rpc: NativeChildRpc,
  key: Uint8Array | string,
): Promise<Buffer | undefined> => {
  const response = await rpc.request(
    NativeMpfRpcKind.MetaOp,
    encodeMetaGet(key),
    NativeMpfRpcKind.MetaResult,
  );
  return decodeMetaGet(response.payload);
};

export const rpcSetMeta = async (
  rpc: NativeChildRpc,
  key: Uint8Array | string,
  value: Uint8Array,
): Promise<void> => {
  await rpc.request(
    NativeMpfRpcKind.MetaOp,
    encodeMetaSet(key, value),
    NativeMpfRpcKind.MetaResult,
  );
};

export const rpcHasRoot = async (
  rpc: NativeChildRpc,
  root: NodeHash,
): Promise<boolean> => {
  const response = await rpc.request(
    NativeMpfRpcKind.MetaOp,
    encodeMetaHasRoot(root),
    NativeMpfRpcKind.MetaResult,
  );
  return decodeMetaBool(response.payload);
};

export const rpcListRetainedRoots = async (
  rpc: NativeChildRpc,
): Promise<NodeHash[]> => {
  const response = await rpc.request(
    NativeMpfRpcKind.MetaOp,
    encodeMetaListRetainedRoots(),
    NativeMpfRpcKind.MetaResult,
  );
  return decodeMetaListRetainedRoots(response.payload);
};

export const rpcDurableRoot = async (
  rpc: NativeChildRpc,
): Promise<NodeHash | undefined> => {
  const { payload } = await rpc.request(
    NativeMpfRpcKind.MetaOp,
    Buffer.from([6]),
    NativeMpfRpcKind.MetaResult,
  );
  if (payload.byteLength === 0) return undefined;
  if (payload.byteLength !== HASH_BYTES)
    throw new Error("Native MPF durable root has invalid length");
  return Buffer.from(payload).toString("hex");
};

export const rpcStoreStats = async (
  rpc: NativeChildRpc,
): Promise<NativeKvStoreStats> => {
  const response = await rpc.request(
    NativeMpfRpcKind.MetaOp,
    encodeMetaStoreStats(),
    NativeMpfRpcKind.MetaResult,
  );
  return decodeMetaStoreStats(response.payload);
};
