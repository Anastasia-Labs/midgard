import {
  encodeNativeMpfEventLog,
  type NativeKvClient,
  type NativeMpfBatchEngine,
  type NativeMpfGenerationHandle,
  NativeMpfMutationRefused,
} from "@al-ft/midgard-mpf-native";

import { type LedgerEntry, LedgerRootMismatchError } from "../ledger-at.js";
import { snapshotBatches } from "./batches.js";
import { EMPTY_LEDGER_ROOT, encodeStepOps } from "./engine.js";
import {
  LedgerNodeMissing,
  LedgerOutputMissing,
  LedgerSnapshotRefused,
} from "./errors.js";
import type { LedgerMutation, LedgerValue } from "./ledger.js";
import type {
  LedgerStorageCounts,
  NodeHash,
  OutRefHex,
  StoredNode,
} from "./storage.js";
import type { LedgerStore } from "./store.js";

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
  readonly outputs: ReadonlyMap<OutRefHex, Buffer>;
};

const READ_BATCH = 1024;

export const exclusive = () => {
  let tail: Promise<unknown> = Promise.resolve();
  return <T>(task: () => Promise<T>): Promise<T> => {
    const run = tail.then(task, task);
    tail = run.catch(() => undefined);
    return run;
  };
};

export const findMutationRefusalIndex = async (
  ledger: LedgerValue,
  mutations: readonly LedgerMutation[],
  keyHex: string,
): Promise<number> => {
  const keyBuf = Buffer.from(keyHex, "hex");
  const reads = await ledger.read([keyBuf]);
  let held = reads.get(keyHex)?.output !== undefined;
  for (const [index, mutation] of mutations.entries()) {
    if (mutation.outRef.toString("hex") !== keyHex) continue;
    if (mutation.type === "delete") {
      if (!held) return index;
      held = false;
    } else {
      if (held) return index;
      held = true;
    }
  }
  return 0;
};

export const collectUnheldReachable = async (
  root: NodeHash,
  readStoredNodes: (
    hashes: readonly NodeHash[],
  ) => Promise<(StoredNode | undefined)[]>,
  readStoredOutputs: (
    outRefs: readonly OutRefHex[],
  ) => Promise<(Buffer | undefined)[]>,
  unheldNode: (hash: NodeHash) => StoredNode | undefined,
  unheldOutput: (outRef: OutRefHex) => Buffer | undefined,
  manageOutputs: boolean,
): Promise<{
  readonly nodes: Map<NodeHash, StoredNode>;
  readonly utxos: [Buffer, Buffer][];
}> => {
  const nodes = new Map<NodeHash, StoredNode>();
  const checked = new Set<NodeHash>();
  const newLeaves: OutRefHex[] = [];
  let level: NodeHash[] = root === EMPTY_LEDGER_ROOT ? [] : [root];
  while (level.length > 0) {
    const unread = [...new Set(level)]
      .filter((h) => !checked.has(h) && !nodes.has(h))
      .sort();
    for (let i = 0; i < unread.length; i += READ_BATCH) {
      const slice = unread.slice(i, i + READ_BATCH);
      const found = await readStoredNodes(slice);
      for (let j = 0; j < slice.length; j += 1) {
        if (found[j] !== undefined) checked.add(slice[j]!);
      }
    }
    const next: NodeHash[] = [];
    for (const hash of unread) {
      if (checked.has(hash) || nodes.has(hash)) continue;
      const node = unheldNode(hash);
      if (node === undefined) throw new LedgerNodeMissing(hash);
      nodes.set(hash, node);
      if (node.__kind === "Leaf") {
        newLeaves.push(node.key);
      } else {
        for (const child of node.children) {
          if (child !== null) next.push(child);
        }
      }
    }
    level = next;
  }
  const utxos: [Buffer, Buffer][] = [];
  const uniqueLeaves = [...new Set(newLeaves)];
  if (uniqueLeaves.length > 0) {
    const missingOutputs: OutRefHex[] = [];
    for (let i = 0; i < uniqueLeaves.length; i += READ_BATCH) {
      const slice = uniqueLeaves.slice(i, i + READ_BATCH);
      const stored = await readStoredOutputs(slice);
      for (let j = 0; j < slice.length; j += 1) {
        if (stored[j] === undefined) missingOutputs.push(slice[j]!);
      }
    }
    for (const outRef of missingOutputs) {
      const output = unheldOutput(outRef);
      if (output === undefined) throw new LedgerOutputMissing(outRef);
      if (manageOutputs) utxos.push([Buffer.from(outRef, "hex"), output]);
    }
  }
  return { nodes, utxos };
};

export const admitFromEmptyKv = async (
  kv: NativeKvClient,
  entries: Iterable<LedgerEntry> | AsyncIterable<LedgerEntry>,
  expectedRoot: string,
  manageOutputs: boolean,
): Promise<NodeHash> => {
  let handle: NativeMpfGenerationHandle | undefined;
  let curRoot: NodeHash = EMPTY_LEDGER_ROOT;
  const utxos: [Buffer, Buffer][] = [];
  try {
    for await (const batch of snapshotBatches(entries)) {
      if (batch.entries.length > 0) {
        const mutations: LedgerMutation[] = batch.entries.map((entry) => ({
          type: "insert",
          ...entry,
        }));
        const { eventOps, outputs } = encodeStepOps([mutations]);
        handle ??= await kv.fork(EMPTY_LEDGER_ROOT);
        const applied = await kv
          .applyIncremental(handle, encodeNativeMpfEventLog(curRoot, eventOps))
          .catch((error: unknown) => {
            if (error instanceof NativeMpfMutationRefused) {
              throw new LedgerSnapshotRefused(Buffer.from(error.keyHex, "hex"));
            }
            throw error;
          });
        curRoot = applied.candidateRoot;
        if (manageOutputs) {
          for (const [k, v] of outputs) {
            utxos.push([Buffer.from(k, "hex"), v]);
          }
        }
      }
      if (batch.last && curRoot !== expectedRoot) {
        throw new LedgerRootMismatchError(
          "ledger snapshot",
          expectedRoot,
          curRoot,
        );
      }
    }
    if (handle !== undefined && curRoot !== EMPTY_LEDGER_ROOT) {
      if (manageOutputs && utxos.length > 0) await kv.putUtxos(utxos);
      await kv.promoteEpoch(handle);
      handle = undefined;
    } else if (handle !== undefined) {
      await kv.discard(handle).catch(() => undefined);
      handle = undefined;
    }
    return curRoot;
  } catch (error) {
    if (handle !== undefined) {
      await kv.discard(handle).catch(() => undefined);
    }
    throw error;
  }
};

export const admitOffTipKv = async (args: {
  readonly kv: NativeKvClient;
  readonly engine: NativeMpfBatchEngine;
  readonly entries: Iterable<LedgerEntry> | AsyncIterable<LedgerEntry>;
  readonly expectedRoot: string;
  readonly durableRoot: NodeHash;
  readonly moveMarker: boolean;
  readonly manageOutputs: boolean;
  readonly readStoredNodes: (
    hashes: readonly NodeHash[],
  ) => Promise<(StoredNode | undefined)[]>;
  readonly readStoredOutputs: (
    outRefs: readonly OutRefHex[],
  ) => Promise<(Buffer | undefined)[]>;
}): Promise<{ readonly root: NodeHash; readonly durableRoot: NodeHash }> => {
  const builtNodes = new Map<NodeHash, StoredNode>();
  const builtOutputs = new Map<OutRefHex, Buffer>();
  let curRoot: NodeHash = EMPTY_LEDGER_ROOT;
  for await (const batch of snapshotBatches(args.entries)) {
    if (batch.entries.length > 0) {
      const mutations: LedgerMutation[] = batch.entries.map((entry) => ({
        type: "insert",
        ...entry,
      }));
      const { eventOps, outputs } = encodeStepOps([mutations]);
      const res = await args.engine
        .apply(curRoot, eventOps[0]!, async (hashes) =>
          hashes.map((h) => builtNodes.get(h)),
        )
        .catch((error: unknown) => {
          if (error instanceof NativeMpfMutationRefused) {
            throw new LedgerSnapshotRefused(Buffer.from(error.keyHex, "hex"));
          }
          throw error;
        });
      curRoot = res.root;
      for (const [h, n] of res.nodes) builtNodes.set(h, n);
      for (const [k, v] of outputs) builtOutputs.set(k, v);
    }
    if (batch.last && curRoot !== args.expectedRoot) {
      throw new LedgerRootMismatchError(
        "ledger snapshot",
        args.expectedRoot,
        curRoot,
      );
    }
  }
  let nextDurable = args.durableRoot;
  if (curRoot === EMPTY_LEDGER_ROOT || (await args.kv.hasRoot(curRoot))) {
    if (args.moveMarker && nextDurable !== curRoot) {
      await args.kv.rewindToRoot({ targetRoot: curRoot });
      nextDurable = curRoot;
    }
  } else {
    const { nodes, utxos } = await collectUnheldReachable(
      curRoot,
      args.readStoredNodes,
      args.readStoredOutputs,
      (h) => builtNodes.get(h),
      (o) => builtOutputs.get(o),
      args.manageOutputs,
    );
    await args.kv.adoptRoot({
      root: curRoot,
      nodes,
      utxos,
      moveMarker: args.moveMarker,
    });
    if (args.moveMarker) nextDurable = curRoot;
  }
  return { root: curRoot, durableRoot: nextDurable };
};
