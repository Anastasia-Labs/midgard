import { mkdirSync } from "node:fs";
import { dirname } from "node:path";

import {
  isSqliteMutexBusy,
  SqliteProcessMutex,
} from "@al-ft/midgard-core/sqlite-process-mutex";
import {
  encodeNativeMpfEventLog,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  type NativeKvClient,
  type NativeMpfEventOp,
  type NativeMpfGenerationHandle,
  NativeMpfMutationRefused,
} from "@al-ft/midgard-mpf-native";

import type { LedgerMutation, LedgerValue } from "./ledger.js";
import type {
  LedgerStorageCounts,
  NodeHash,
  OutRefHex,
  StoredNode,
} from "./storage.js";
import type { LedgerStore } from "./store.js";

const VERIFIED_HEAD_META_KEY = "verified_head";

export type OpenNativeKvLedgerStoreOptions = Readonly<{
  /** Directory path for the Rust binary KV store. */
  path: string;
  binaryPath?: string;
  binarySha256?: string;
  nodeCacheBytes?: number;
  /** Optional external output reader; when omitted, outputs are stored in Rust `utxos`. */
  readOutputs?: (
    outRefs: readonly OutRefHex[],
  ) => Promise<(Buffer | undefined)[]>;
}>;

export type NativeKvLedgerStorageHandle = Readonly<{
  readonly verifiedHead: {
    read(): Promise<string | undefined>;
    write(headerHash: string): Promise<void>;
  };
  counts(): Promise<LedgerStorageCounts>;
  readNodes(hashes: readonly NodeHash[]): Promise<(StoredNode | undefined)[]>;
  readOutputs(outRefs: readonly OutRefHex[]): Promise<(Buffer | undefined)[]>;
  retainedRoots(): Promise<NodeHash[]>;
  close(): Promise<void>;
}>;

export type NativeKvLedgerStoreHandle = Readonly<{
  readonly store: LedgerStore;
  readonly storage: NativeKvLedgerStorageHandle;
  close(): Promise<void>;
}>;

export type StagedRef = {
  readonly handle: NativeMpfGenerationHandle;
  readonly baseRoot: NodeHash;
  readonly candidateRoot: NodeHash;
  readonly outputs: Map<OutRefHex, Buffer>;
};

export type DetachedStagedOps = {
  readonly parent: LedgerValue;
  readonly eventOps: readonly (readonly NativeMpfEventOp[])[];
  readonly outputs: ReadonlyMap<OutRefHex, Buffer>;
};

export const acquireNativeKvLease = (path: string): SqliteProcessMutex => {
  mkdirSync(dirname(path), { recursive: true });
  try {
    return SqliteProcessMutex.acquire(`${path}.writer-lease`);
  } catch (error) {
    if (isSqliteMutexBusy(error)) {
      throw new Error(`ledger database ${path} is open in another process`);
    }
    throw error;
  }
};

// Only the active generation owns this map. Detached ledgers keep their
// individual step outputs and can still materialize earlier states.
const mergeStagedOutputs = (
  merged: Map<OutRefHex, Buffer>,
  steps: readonly (readonly LedgerMutation[])[],
  stepOutputs: ReadonlyMap<OutRefHex, Buffer>,
): Map<OutRefHex, Buffer> => {
  for (const mutations of steps) {
    for (const mutation of mutations) {
      const hex = mutation.outRef.toString("hex");
      if (mutation.type === "delete") {
        merged.delete(hex);
      } else {
        const out = stepOutputs.get(hex);
        if (out !== undefined) merged.set(hex, out);
      }
    }
  }
  return merged;
};

export const applyEventOpsChunksOnKv = async (args: {
  readonly kv: NativeKvClient;
  readonly handle: NativeMpfGenerationHandle;
  readonly startRoot: NodeHash;
  readonly eventOps: readonly (readonly NativeMpfEventOp[])[];
  readonly transactional: boolean;
  readonly onMutated?: () => void;
}): Promise<{
  readonly candidateRoot: NodeHash;
  readonly eventRoots: NodeHash[];
}> => {
  const { kv, handle, eventOps, transactional, onMutated } = args;
  const maxEvents = NATIVE_MPF_OWNER_DEFAULT_CAPS.maxEvents;
  const maxOps = NATIVE_MPF_OWNER_DEFAULT_CAPS.maxOps;
  let totalOps = 0;
  for (const ops of eventOps) totalOps += ops.length;

  if (eventOps.length <= maxEvents && totalOps <= maxOps) {
    const log = encodeNativeMpfEventLog(args.startRoot, eventOps);
    const applied = transactional
      ? await kv.applyIncremental(handle, log)
      : await kv.applyEvents(handle, log);
    onMutated?.();
    return {
      candidateRoot: applied.candidateRoot,
      eventRoots: [...applied.eventRoots],
    };
  }

  let curRoot = args.startRoot;
  const allRoots: NodeHash[] = [];
  let chunk: (readonly NativeMpfEventOp[])[] = [];
  let chunkOps = 0;
  const flush = async () => {
    if (chunk.length === 0) return;
    const applied = await kv.applyIncremental(
      handle,
      encodeNativeMpfEventLog(curRoot, chunk),
    );
    onMutated?.();
    curRoot = applied.candidateRoot;
    allRoots.push(...applied.eventRoots);
    chunk = [];
    chunkOps = 0;
  };
  for (const ops of eventOps) {
    if (ops.length > maxOps) {
      await flush();
      for (let start = 0; start < ops.length; start += maxOps) {
        const applied = await kv.applyIncremental(
          handle,
          encodeNativeMpfEventLog(curRoot, [ops.slice(start, start + maxOps)]),
        );
        onMutated?.();
        curRoot = applied.candidateRoot;
      }
      allRoots.push(curRoot);
      continue;
    }
    if (chunk.length >= maxEvents || chunkOps + ops.length > maxOps) {
      await flush();
    }
    chunk.push(ops);
    chunkOps += ops.length;
  }
  await flush();
  return { candidateRoot: curRoot, eventRoots: allRoots };
};

export type StagedFastOutcome =
  | { readonly kind: "skip" }
  | { readonly kind: "same"; readonly eventRoots: readonly NodeHash[] }
  | { readonly kind: "refused"; readonly error: NativeMpfMutationRefused }
  | {
      readonly kind: "staged";
      readonly ref: StagedRef;
      readonly eventRoots: readonly NodeHash[];
    };

export const runFastKvApplyLocked = async (args: {
  readonly kv: NativeKvClient;
  readonly durableRoot: NodeHash;
  readonly ledgerRoot: NodeHash;
  readonly ledgerStaged: StagedRef | undefined;
  readonly isActiveStaged: boolean;
  readonly materializeActive: () => Promise<void>;
  readonly clearActiveOnMutatedFailure: () => void;
  readonly steps: readonly (readonly LedgerMutation[])[];
  readonly eventOps: readonly (readonly NativeMpfEventOp[])[];
  readonly outputs: ReadonlyMap<OutRefHex, Buffer>;
  readonly singleChunk: boolean;
}): Promise<StagedFastOutcome> => {
  const { kv, eventOps, steps, outputs } = args;
  if (
    args.ledgerStaged !== undefined &&
    args.isActiveStaged &&
    args.ledgerStaged.baseRoot === args.durableRoot
  ) {
    const prevRef = args.ledgerStaged;
    let mutated = false;
    try {
      const applied = await applyEventOpsChunksOnKv({
        kv,
        handle: prevRef.handle,
        startRoot: args.ledgerRoot,
        eventOps,
        transactional: true,
        onMutated: () => {
          mutated = true;
        },
      });
      if (applied.candidateRoot === args.ledgerRoot) {
        return { kind: "same", eventRoots: applied.eventRoots };
      }
      return {
        kind: "staged",
        ref: {
          handle: prevRef.handle,
          baseRoot: prevRef.baseRoot,
          candidateRoot: applied.candidateRoot,
          outputs: mergeStagedOutputs(prevRef.outputs, steps, outputs),
        },
        eventRoots: applied.eventRoots,
      };
    } catch (error) {
      if (mutated) {
        args.clearActiveOnMutatedFailure();
        await kv.discard(prevRef.handle).catch(() => undefined);
      }
      if (error instanceof NativeMpfMutationRefused) {
        return { kind: "refused", error };
      }
      throw error;
    }
  }
  if (args.ledgerStaged !== undefined || args.ledgerRoot !== args.durableRoot) {
    return { kind: "skip" };
  }
  await args.materializeActive();
  const handle = await kv.fork(args.durableRoot);
  try {
    const applied = await applyEventOpsChunksOnKv({
      kv,
      handle,
      startRoot: args.durableRoot,
      eventOps,
      transactional: !args.singleChunk,
    });
    if (applied.candidateRoot === args.ledgerRoot) {
      await kv.discard(handle).catch(() => undefined);
      return { kind: "same", eventRoots: applied.eventRoots };
    }
    return {
      kind: "staged",
      ref: {
        handle,
        baseRoot: args.durableRoot,
        candidateRoot: applied.candidateRoot,
        outputs: mergeStagedOutputs(new Map(), steps, outputs),
      },
      eventRoots: applied.eventRoots,
    };
  } catch (error) {
    await kv.discard(handle).catch(() => undefined);
    if (error instanceof NativeMpfMutationRefused) {
      return { kind: "refused", error };
    }
    throw error;
  }
};

export const createNativeKvStorageHandle = (args: {
  readonly ensureClient: () => Promise<NativeKvClient>;
  readonly readStoredNodes: (
    hashes: readonly NodeHash[],
  ) => Promise<(StoredNode | undefined)[]>;
  readonly readStoredOutputs: (
    outRefs: readonly OutRefHex[],
  ) => Promise<(Buffer | undefined)[]>;
  readonly close: () => Promise<void>;
}): NativeKvLedgerStorageHandle => ({
  verifiedHead: {
    read: async () =>
      (
        await (await args.ensureClient()).getMeta(VERIFIED_HEAD_META_KEY)
      )?.toString("hex"),
    write: async (headerHash) => {
      await (
        await args.ensureClient()
      ).setMeta(VERIFIED_HEAD_META_KEY, Buffer.from(headerHash, "hex"));
    },
  },
  counts: async () => {
    const stats = await (await args.ensureClient()).storeStats();
    return {
      nodes: stats.nodeCount,
      outputs: stats.utxoCount,
      roots: stats.retainedRootCount,
      nodeRefs: stats.nodeCount,
      outputRefs: stats.utxoCount,
      dead: 0,
    };
  },
  readNodes: args.readStoredNodes,
  readOutputs: args.readStoredOutputs,
  retainedRoots: async () =>
    await (await args.ensureClient()).listRetainedRoots(),
  close: args.close,
});
