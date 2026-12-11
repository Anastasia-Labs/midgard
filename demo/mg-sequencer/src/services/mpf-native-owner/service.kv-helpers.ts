import {
  EMPTY_LEDGER_ROOT,
  type Ledger,
  ledgerAt,
  LedgerNodeMissing,
  LedgerNotRetained,
  ledgerReads,
  type LedgerSource,
  type NodeHash,
  type StoredNode,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  type AdoptRootOptions,
  decodeEpochPromoted,
  decodeMetaBool,
  decodeMetaGet,
  decodeMetaListRetainedRoots,
  decodeMetaStoreStats,
  decodeNodesRead,
  decodeRootAdopted,
  decodeRootRewound,
  decodeRootsRetained,
  decodeWitnessProof,
  encodeAdoptRoot,
  encodeMetaGet,
  encodeMetaHasRoot,
  encodeMetaListRetainedRoots,
  encodeMetaStoreStats,
  encodePromoteEpoch,
  encodeProveWitness,
  encodeReadNodes,
  encodeRetainRoots,
  encodeRewindToRoot,
  hashRecoveryId,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  type NativeChildRpc,
  type NativeKvStoreStats,
  NativeMpfClosureIncomplete,
  NativeMpfRestoreReadFailed,
  NativeMpfRootNotRetained,
  NativeMpfRpcKind,
  type NativeMpfWitnessMode,
  type NativeMpfWitnessResult,
  type PromoteEpochResult,
  type RetainRootsResult,
  type RewindToRootOptions,
  type RewindToRootResult,
} from "@al-ft/midgard-mpf-native";

import type { LedgerOutputReader } from "./service.open-ledger.js";

const UNAVAILABLE_FRONTIER_PREFIX =
  "Architecture F mutation crossed unavailable frontier ";
const MISSING_COLD_PREFIX = "missing cold subtree ";
const READ_BATCH = 1024;

export const classifyKvApplyError = (
  error: unknown,
  baseRoot: string,
): unknown => {
  if (!(error instanceof Error)) return error;
  if (error.message.startsWith(UNAVAILABLE_FRONTIER_PREFIX)) {
    const hash = error.message.slice(UNAVAILABLE_FRONTIER_PREFIX.length).trim();
    if (/^[0-9a-f]{64}$/.test(hash)) {
      return new NativeMpfClosureIncomplete(baseRoot, [hash]);
    }
  }
  if (error.message.startsWith(MISSING_COLD_PREFIX)) {
    const hash = error.message.slice(MISSING_COLD_PREFIX.length).trim();
    if (/^[0-9a-f]{64}$/.test(hash)) {
      return new NativeMpfClosureIncomplete(baseRoot, [hash]);
    }
  }
  return error;
};

export const kvStoreStats = async (
  rpc: NativeChildRpc,
): Promise<NativeKvStoreStats> => {
  const res = await rpc.request(
    NativeMpfRpcKind.MetaOp,
    encodeMetaStoreStats(),
    NativeMpfRpcKind.MetaResult,
  );
  return decodeMetaStoreStats(res.payload);
};

export const kvHasRoot = async (
  rpc: NativeChildRpc,
  root: NodeHash,
): Promise<boolean> => {
  if (root === EMPTY_LEDGER_ROOT) return true;
  const res = await rpc.request(
    NativeMpfRpcKind.MetaOp,
    encodeMetaHasRoot(root),
    NativeMpfRpcKind.MetaResult,
  );
  return decodeMetaBool(res.payload);
};

export const kvListRetainedRoots = async (
  rpc: NativeChildRpc,
): Promise<NodeHash[]> => {
  const res = await rpc.request(
    NativeMpfRpcKind.MetaOp,
    encodeMetaListRetainedRoots(),
    NativeMpfRpcKind.MetaResult,
  );
  return decodeMetaListRetainedRoots(res.payload);
};

export const kvGetRecoveryReceipt = async (
  rpc: NativeChildRpc,
  recoveryId: string,
): Promise<string | undefined> => {
  const key = Buffer.concat([
    Buffer.from("recovery:", "utf8"),
    hashRecoveryId(recoveryId),
  ]);
  const res = await rpc.request(
    NativeMpfRpcKind.MetaOp,
    encodeMetaGet(key),
    NativeMpfRpcKind.MetaResult,
  );
  return decodeMetaGet(res.payload)?.toString("utf8");
};

export const kvReadNodes = async (
  rpc: NativeChildRpc,
  hashes: readonly NodeHash[],
): Promise<(StoredNode | undefined)[]> => {
  if (hashes.length === 0) return [];
  const res = await rpc.request(
    NativeMpfRpcKind.ReadNodes,
    encodeReadNodes(hashes),
    NativeMpfRpcKind.NodesRead,
  );
  return decodeNodesRead(res.payload, hashes);
};

export const kvProveWitness = async (
  rpc: NativeChildRpc,
  root: NodeHash,
  key: Uint8Array,
  mode: NativeMpfWitnessMode = "auto",
): Promise<NativeMpfWitnessResult> => {
  const res = await rpc.request(
    NativeMpfRpcKind.ProveWitness,
    encodeProveWitness(root, key, mode),
    NativeMpfRpcKind.WitnessProof,
  );
  return decodeWitnessProof(res.payload);
};

export const kvPromoteEpoch = async (
  rpc: NativeChildRpc,
  generationId: Uint8Array,
  requestedEpoch = 0,
): Promise<PromoteEpochResult> => {
  const res = await rpc.request(
    NativeMpfRpcKind.PromoteEpoch,
    encodePromoteEpoch(generationId, requestedEpoch),
    NativeMpfRpcKind.EpochPromoted,
    false,
    NATIVE_MPF_OWNER_DEFAULT_CAPS.promotionTimeoutMs,
  );
  return decodeEpochPromoted(res.payload);
};

export const kvRewindToRoot = async (
  rpc: NativeChildRpc,
  options: RewindToRootOptions,
): Promise<RewindToRootResult> => {
  try {
    const res = await rpc.request(
      NativeMpfRpcKind.RewindToRoot,
      encodeRewindToRoot(options),
      NativeMpfRpcKind.RootRewound,
      false,
      NATIVE_MPF_OWNER_DEFAULT_CAPS.promotionTimeoutMs,
    );
    return decodeRootRewound(res.payload);
  } catch (error) {
    if (
      error instanceof Error &&
      error.message.startsWith("RootNotRetained:")
    ) {
      throw new NativeMpfRootNotRetained(options.targetRoot, {
        cause: new LedgerNotRetained(options.targetRoot),
      });
    }
    throw error;
  }
};

export const kvRetainRoots = async (
  rpc: NativeChildRpc,
  roots: Iterable<NodeHash>,
): Promise<RetainRootsResult> => {
  const res = await rpc.request(
    NativeMpfRpcKind.RetainRoots,
    encodeRetainRoots(roots),
    NativeMpfRpcKind.RootsRetained,
    false,
    NATIVE_MPF_OWNER_DEFAULT_CAPS.promotionTimeoutMs,
  );
  return decodeRootsRetained(res.payload);
};

export const kvAdoptRoot = async (
  rpc: NativeChildRpc,
  options: AdoptRootOptions,
) => {
  const res = await rpc.request(
    NativeMpfRpcKind.AdoptRoot,
    encodeAdoptRoot(options),
    NativeMpfRpcKind.RootAdopted,
    false,
    NATIVE_MPF_OWNER_DEFAULT_CAPS.promotionTimeoutMs,
  );
  return decodeRootAdopted(res.payload);
};

export const assertRetainedForRestore = async (
  checkRetained: (root: NodeHash) => Promise<boolean>,
  targetRoot: NodeHash,
): Promise<void> => {
  let retained: boolean;
  try {
    retained = await checkRetained(targetRoot);
  } catch (cause) {
    throw new NativeMpfRestoreReadFailed(targetRoot, { cause });
  }
  if (!retained) {
    throw new NativeMpfRootNotRetained(targetRoot, {
      cause: new LedgerNotRetained(targetRoot),
    });
  }
};

export const createOwnerLedgerSource = (
  getRpc: () => Promise<NativeChildRpc>,
  readOutputs: LedgerOutputReader,
): LedgerSource => ({
  node: async (hash) => (await kvReadNodes(await getRpc(), [hash]))[0],
  nodes: async (hashes) => await kvReadNodes(await getRpc(), hashes),
  outputs: readOutputs,
  proveWitness: async (root, key, mode) => {
    try {
      return (await kvProveWitness(await getRpc(), root, key, mode)).proofCbor;
    } catch (error) {
      if (
        error instanceof Error &&
        error.message.startsWith("RootNotRetained:")
      ) {
        throw new LedgerNodeMissing(root);
      }
      throw error;
    }
  },
});

export const openOwnerLedgerAt = async (
  getRpc: () => Promise<NativeChildRpc>,
  source: LedgerSource,
  root: NodeHash,
): Promise<Ledger> => {
  if (root !== EMPTY_LEDGER_ROOT && !(await kvHasRoot(await getRpc(), root))) {
    throw new LedgerNotRetained(root);
  }
  return ledgerAt(root, source);
};

export const persistOwnerLedgerView = async (
  rpc: NativeChildRpc,
  ledger: Ledger,
): Promise<void> => {
  if (
    ledger.root === EMPTY_LEDGER_ROOT ||
    (await kvHasRoot(rpc, ledger.root))
  ) {
    return;
  }
  const reader = ledgerReads(ledger);
  const nodes = new Map<NodeHash, StoredNode>();
  const checked = new Set<NodeHash>();
  let level: NodeHash[] = [ledger.root];
  while (level.length > 0) {
    const unread = [...new Set(level)]
      .filter((h) => !checked.has(h) && !nodes.has(h))
      .sort();
    for (let i = 0; i < unread.length; i += READ_BATCH) {
      const slice = unread.slice(i, i + READ_BATCH);
      const found = await kvReadNodes(rpc, slice);
      for (let j = 0; j < slice.length; j += 1) {
        if (found[j] !== undefined) checked.add(slice[j]!);
      }
    }
    const next: NodeHash[] = [];
    for (const hash of unread) {
      if (checked.has(hash) || nodes.has(hash)) continue;
      const node = await reader.node(hash);
      if (node === undefined) throw new LedgerNodeMissing(hash);
      nodes.set(hash, node);
      if (node.__kind === "Branch") {
        for (const child of node.children) {
          if (child !== null) next.push(child);
        }
      }
    }
    level = next;
  }
  await kvAdoptRoot(rpc, { root: ledger.root, nodes, moveMarker: false });
};
