import {
  EMPTY_LEDGER_ROOT,
  type Ledger,
  LedgerNodeMissing,
  LedgerNotRetained,
  ledgerReads,
  type LedgerSource,
  type NodeHash,
  type StoredNode,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  encodeReadMembership,
  hashRecoveryId,
  type NativeChildRpc,
  NativeMpfClosureIncomplete,
  NativeMpfRestoreReadFailed,
  NativeMpfRootNotRetained,
  type RewindToRootOptions,
  type RewindToRootResult,
  rpcAdoptRoot,
  rpcDurableRoot,
  rpcGetMeta,
  rpcHasRoot,
  rpcListRetainedRoots,
  rpcPromoteEpoch,
  rpcProveWitness,
  rpcReadMembership,
  rpcReadNodes,
  rpcRetainRoots,
  rpcRewindToRoot,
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

export const kvDurableRoot = rpcDurableRoot;

export const kvHasRoot = async (
  rpc: NativeChildRpc,
  root: NodeHash,
): Promise<boolean> => {
  if (root === EMPTY_LEDGER_ROOT) return true;
  return await rpcHasRoot(rpc, root);
};

export const kvGetRecoveryReceipt = async (
  rpc: NativeChildRpc,
  recoveryId: string,
): Promise<string | undefined> => {
  const key = Buffer.concat([
    Buffer.from("recovery:", "utf8"),
    hashRecoveryId(recoveryId),
  ]);
  return (await rpcGetMeta(rpc, key))?.toString("utf8");
};

export const kvReadNodes = rpcReadNodes;
export const kvProveWitness = rpcProveWitness;
export const kvPromoteEpoch = rpcPromoteEpoch;
export const kvRetainRoots = rpcRetainRoots;
export const kvListRetainedRoots = rpcListRetainedRoots;
export const kvAdoptRoot = rpcAdoptRoot;

export const kvRewindToRoot = async (
  rpc: NativeChildRpc,
  options: RewindToRootOptions,
): Promise<RewindToRootResult> => {
  try {
    return await rpcRewindToRoot(rpc, options);
  } catch (error) {
    if (error instanceof NativeMpfRootNotRetained) {
      throw new NativeMpfRootNotRetained(options.targetRoot, {
        cause: new LedgerNotRetained(options.targetRoot),
      });
    }
    throw error;
  }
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
  node: async (hash) => (await rpcReadNodes(await getRpc(), [hash]))[0],
  nodes: async (hashes) => await rpcReadNodes(await getRpc(), hashes),
  outputs: readOutputs,
  readMembership: async (root, keys) =>
    rpcReadMembership(await getRpc(), encodeReadMembership(root, keys)),
  proveWitness: async (root, key, mode) => {
    try {
      return (await rpcProveWitness(await getRpc(), root, key, mode)).proofCbor;
    } catch (error) {
      if (error instanceof NativeMpfRootNotRetained) {
        throw new LedgerNodeMissing(root);
      }
      throw error;
    }
  },
});

export const openOwnerLedgerAt = async (
  getRpc: () => Promise<NativeChildRpc>,
  at: (root: NodeHash) => Ledger,
  root: NodeHash,
): Promise<Ledger> => {
  if (root !== EMPTY_LEDGER_ROOT && !(await kvHasRoot(await getRpc(), root))) {
    throw new LedgerNotRetained(root);
  }
  return at(root);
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
      const found = await rpcReadNodes(rpc, slice);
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
  await rpcAdoptRoot(rpc, { root: ledger.root, nodes, moveMarker: false });
};
