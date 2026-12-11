import { timingSafeEqual } from "node:crypto";

import {
  computeBinarySha256,
  defaultNativeMpfOwnerBinaryPath,
  type NativeChildRpc,
  setChildRoot,
  startNativeChild,
} from "./child-rpc.js";
import { toBufferView } from "./codec.js";
import { encodeNativeMpfEventLog } from "./event-log.js";
import {
  readCgroupMemoryBudget,
  resolveNativeMpfReplicaNodeCacheBytes,
} from "./memory-budget.js";
import {
  encodeTrustedStoredNodeRecord,
  parsePromotionRecordsMap,
} from "./node-codec.js";
import {
  HASH_BYTES,
  NATIVE_MPF_APPLY_MAX_NODE_ROUNDS,
  NATIVE_MPF_EMPTY_ROOT,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NativeMpfClosureIncomplete,
  NativeMpfMutationRefused,
  NativeMpfRpcKind,
} from "./protocol.js";
import {
  decodeNeedNodes,
  decodeNodesProvided,
  encodeProvideNodes,
} from "./rpc-payloads.js";
import type { NativeMpfEventOp, NodeHash, StoredNode } from "./types.js";

const KEY_EXISTS_PREFIX = "Architecture F key already exists: ";
const KEY_ABSENT_PREFIX = "Architecture F key is absent: ";
const EXPECTED_APPLIED_OR_NEED_NODES: ReadonlySet<NativeMpfRpcKind> = new Set([
  NativeMpfRpcKind.Applied,
  NativeMpfRpcKind.NeedNodes,
]);

export type NativeMpfBatchEngineOptions = {
  /** Path to `architecture-g-owner`; defaults to this package's release binary. */
  readonly binaryPath?: string;
  /** Expected lowercase SHA-256 of the binary; computed once if omitted. */
  readonly binarySha256?: string;
  /** Optional explicit child node cache budget in bytes; auto-sized from cgroup/host memory when omitted. */
  readonly nodeCacheBytes?: number;
  readonly maxFrameBytes?: number;
  readonly maxChunkBytes?: number;
  readonly requestTimeoutMs?: number;
};

export type NativeMpfBatchApplyResult = {
  readonly root: NodeHash;
  readonly nodes: ReadonlyMap<NodeHash, StoredNode>;
};

export type NativeMpfBatchApplyEventsResult = {
  readonly root: NodeHash;
  /** Post-event root after each event in `events`, in order. */
  readonly roots: readonly NodeHash[];
  readonly nodes: ReadonlyMap<NodeHash, StoredNode>;
};

export type NativeMpfBatchEngine = {
  /**
   * Applies `ops` in order on `baseRoot` inside the Rust `architecture-g-owner`
   * process, fetching any cold trie nodes via `readNodes`, and returns the new
   * root plus every newly created reachable `StoredNode`.
   */
  readonly apply: (
    baseRoot: NodeHash,
    ops: readonly NativeMpfEventOp[],
    readNodes: (
      hashes: readonly NodeHash[],
    ) => Promise<(StoredNode | undefined)[]>,
  ) => Promise<NativeMpfBatchApplyResult>;
  /**
   * Applies a sequence of events in order on `baseRoot` in batched Rust
   * `ApplyEvents` RPC(s), returning the final root, every intermediate
   * post-event root in `roots`, and all newly created reachable `StoredNode`s.
   */
  readonly applyEvents: (
    baseRoot: NodeHash,
    events: readonly (readonly NativeMpfEventOp[])[],
    readNodes: (
      hashes: readonly NodeHash[],
    ) => Promise<(StoredNode | undefined)[]>,
  ) => Promise<NativeMpfBatchApplyEventsResult>;
  readonly close: () => Promise<void>;
};

const classifyApplyError = (error: unknown): unknown => {
  if (!(error instanceof Error)) return error;
  if (error.message.startsWith(KEY_EXISTS_PREFIX)) {
    return new NativeMpfMutationRefused(
      "present",
      error.message.slice(KEY_EXISTS_PREFIX.length).trim(),
      { cause: error },
    );
  }
  if (error.message.startsWith(KEY_ABSENT_PREFIX)) {
    return new NativeMpfMutationRefused(
      "absent",
      error.message.slice(KEY_ABSENT_PREFIX.length).trim(),
      { cause: error },
    );
  }
  return error;
};

const assertPromotionEndMetadata = (
  payload: Buffer,
  generationId: Uint8Array,
  baseRoot: string,
  candidateRoot: string,
  recordCount: number,
): void => {
  if (
    payload.byteLength !== 116 ||
    !timingSafeEqual(payload.subarray(0, 16), generationId) ||
    payload.subarray(16, 48).toString("hex") !== baseRoot ||
    payload.subarray(48, 80).toString("hex") !== candidateRoot ||
    payload.readUInt32LE(80) !== recordCount
  ) {
    throw new Error("Native MPF PromotionEnd metadata mismatch");
  }
};

/**
 * Long-lived Rust `architecture-g-owner` batch engine for `LedgerStore`.
 * Operations serialize through one queue; the child keeps a bounded
 * content-addressed trie node cache across sequential blocks and root moves.
 */
export const createNativeMpfBatchEngine = (
  options: NativeMpfBatchEngineOptions = {},
): NativeMpfBatchEngine => {
  const binaryPath = options.binaryPath ?? defaultNativeMpfOwnerBinaryPath();
  if (
    options.nodeCacheBytes !== undefined &&
    (!Number.isSafeInteger(options.nodeCacheBytes) ||
      options.nodeCacheBytes < 0)
  ) {
    throw new Error("nodeCacheBytes must be a non-negative safe integer");
  }
  const maxFrameBytes =
    options.maxFrameBytes ?? NATIVE_MPF_OWNER_DEFAULT_CAPS.maxFrameBytes;
  const maxChunkBytes =
    options.maxChunkBytes ?? NATIVE_MPF_OWNER_DEFAULT_CAPS.maxChunkBytes;
  const requestTimeoutMs =
    options.requestTimeoutMs ?? NATIVE_MPF_OWNER_DEFAULT_CAPS.requestTimeoutMs;

  let resolvedSha256: string | undefined = options.binarySha256;
  let resolvedNodeCacheBytes: number | undefined = options.nodeCacheBytes;
  let rpc: NativeChildRpc | undefined;
  let currentRoot: NodeHash = NATIVE_MPF_EMPTY_ROOT;
  let closed = false;
  let tail: Promise<unknown> = Promise.resolve();

  const exclusive = <T>(task: () => Promise<T>): Promise<T> => {
    const run = tail.then(task, task);
    tail = run.catch(() => undefined);
    return run;
  };

  const ensureChild = async (root: NodeHash): Promise<NativeChildRpc> => {
    if (closed) throw new Error("Native MPF batch engine is closed");
    if (rpc !== undefined && !rpc.isClosed) {
      if (currentRoot !== root) {
        await setChildRoot(rpc, root);
        currentRoot = root;
      }
      return rpc;
    }
    const computedNow = resolvedSha256 === undefined;
    resolvedSha256 ??= await computeBinarySha256(binaryPath);
    resolvedNodeCacheBytes ??= resolveNativeMpfReplicaNodeCacheBytes({
      cgroup: await readCgroupMemoryBudget(),
    });
    rpc = await startNativeChild({
      options: {
        binaryPath,
        binarySha256: resolvedSha256,
        skipBinaryHashCheck: computedNow,
        maxFrameBytes,
        requestTimeoutMs,
        nodeCacheBytes: resolvedNodeCacheBytes,
      },
      root,
    });
    currentRoot = root;
    return rpc;
  };

  const applyEventsChunk = async (
    baseRoot: NodeHash,
    events: readonly (readonly NativeMpfEventOp[])[],
    readNodes: (
      hashes: readonly NodeHash[],
    ) => Promise<(StoredNode | undefined)[]>,
  ): Promise<NativeMpfBatchApplyEventsResult> => {
    if (events.length === 0) {
      return { root: baseRoot, roots: [], nodes: new Map() };
    }
    let totalOps = 0;
    for (const event of events) totalOps += event.length;
    if (totalOps === 0) {
      return {
        root: baseRoot,
        roots: events.map(() => baseRoot),
        nodes: new Map(),
      };
    }
    const child = await ensureChild(baseRoot);
    const forked = await child.request(
      NativeMpfRpcKind.Fork,
      Buffer.from(baseRoot, "hex"),
      NativeMpfRpcKind.Forked,
    );
    const forkPayload = toBufferView(forked.payload);
    if (
      forkPayload.length !== 48 ||
      forkPayload.subarray(16).toString("hex") !== baseRoot
    ) {
      throw new Error("Native MPF Forked payload is invalid");
    }
    const generationId = forkPayload.subarray(0, 16);
    let completed = false;
    try {
      const applyRequest = encodeNativeMpfEventLog(
        baseRoot,
        events,
        generationId,
      );
      let appliedPayload: Buffer | undefined;
      for (let round = 0; ; round += 1) {
        const response = await child.request(
          NativeMpfRpcKind.ApplyEvents,
          applyRequest,
          EXPECTED_APPLIED_OR_NEED_NODES,
          false,
          NATIVE_MPF_OWNER_DEFAULT_CAPS.applyTimeoutMs,
        );
        if (response.kind === NativeMpfRpcKind.Applied) {
          appliedPayload = toBufferView(response.payload);
          break;
        }
        if (round === NATIVE_MPF_APPLY_MAX_NODE_ROUNDS) {
          throw new Error(
            `Native MPF apply from ${baseRoot} still needs nodes after ${NATIVE_MPF_APPLY_MAX_NODE_ROUNDS.toString()} rounds`,
          );
        }
        const hashes = decodeNeedNodes(response.payload, generationId);
        const found = await readNodes(hashes);
        const missing = hashes.filter((_, index) => found[index] === undefined);
        if (missing.length > 0) {
          throw new NativeMpfClosureIncomplete(baseRoot, missing);
        }
        const records = hashes.map((hash, index) =>
          encodeTrustedStoredNodeRecord(hash, found[index]!),
        );
        for (const frame of encodeProvideNodes(records, maxChunkBytes)) {
          const ack = await child.request(
            NativeMpfRpcKind.ProvideNodes,
            frame.payload,
            NativeMpfRpcKind.NodesProvided,
          );
          if (decodeNodesProvided(ack.payload) !== frame.count) {
            throw new Error("Native MPF NodesProvided count mismatch");
          }
        }
      }

      if (
        appliedPayload.length !== 84 + events.length * HASH_BYTES + 16 ||
        !timingSafeEqual(appliedPayload.subarray(0, 16), generationId) ||
        appliedPayload.readUInt32LE(80) !== events.length
      ) {
        throw new Error("Native MPF Applied payload is invalid");
      }
      const candidateRoot = appliedPayload.subarray(16, 48).toString("hex");
      const roots: NodeHash[] = new Array(events.length);
      for (let index = 0; index < events.length; index += 1) {
        const start = 84 + index * HASH_BYTES;
        roots[index] = appliedPayload
          .subarray(start, start + HASH_BYTES)
          .toString("hex");
      }

      const { frame: endFrame, bytes: recordBytes } = await child.promotion(
        generationId,
        NATIVE_MPF_OWNER_DEFAULT_CAPS.promotionTimeoutMs,
      );
      const nodes = parsePromotionRecordsMap(recordBytes);
      assertPromotionEndMetadata(
        toBufferView(endFrame.payload),
        generationId,
        baseRoot,
        candidateRoot,
        nodes.size,
      );

      const committed = await child.request(
        NativeMpfRpcKind.PromotionCommitted,
        generationId,
        NativeMpfRpcKind.PromotionCommitted,
      );
      if (toBufferView(committed.payload).toString("hex") !== candidateRoot) {
        throw new Error("Native MPF PromotionCommitted root mismatch");
      }
      currentRoot = candidateRoot;
      completed = true;
      return { root: candidateRoot, roots, nodes };
    } catch (error) {
      if (!completed && !child.isClosed) {
        await child
          .request(
            NativeMpfRpcKind.Discard,
            generationId,
            NativeMpfRpcKind.Discarded,
          )
          .catch(() => undefined);
      }
      throw classifyApplyError(error);
    }
  };

  const makeMergedNodeReader =
    (
      mergedNodes: ReadonlyMap<NodeHash, StoredNode>,
      readNodes: (
        hashes: readonly NodeHash[],
      ) => Promise<(StoredNode | undefined)[]>,
    ) =>
    async (
      hashes: readonly NodeHash[],
    ): Promise<(StoredNode | undefined)[]> => {
      const out = hashes.map((hash) => mergedNodes.get(hash));
      const missing = hashes.filter((_, index) => out[index] === undefined);
      if (missing.length === 0) return out;
      const fetched = await readNodes(missing);
      let cursor = 0;
      return out.map((node) => node ?? fetched[cursor++]);
    };

  const applyFlatOps = async (
    baseRoot: NodeHash,
    ops: readonly NativeMpfEventOp[],
    readNodes: (
      hashes: readonly NodeHash[],
    ) => Promise<(StoredNode | undefined)[]>,
  ): Promise<NativeMpfBatchApplyResult> => {
    const maxOps = NATIVE_MPF_OWNER_DEFAULT_CAPS.maxOps;
    if (ops.length <= maxOps) {
      const result = await applyEventsChunk(baseRoot, [ops], readNodes);
      return { root: result.root, nodes: result.nodes };
    }
    const mergedNodes = new Map<NodeHash, StoredNode>();
    let root = baseRoot;
    const readWithMerged = makeMergedNodeReader(mergedNodes, readNodes);
    for (let start = 0; start < ops.length; start += maxOps) {
      const chunk = await applyEventsChunk(
        root,
        [ops.slice(start, start + maxOps)],
        readWithMerged,
      );
      root = chunk.root;
      for (const [hash, node] of chunk.nodes) mergedNodes.set(hash, node);
    }
    return { root, nodes: mergedNodes };
  };

  return {
    apply: (baseRoot, ops, readNodes) =>
      exclusive(() => applyFlatOps(baseRoot, ops, readNodes)),

    applyEvents: (baseRoot, events, readNodes) =>
      exclusive(async () => {
        if (events.length === 0) {
          return { root: baseRoot, roots: [], nodes: new Map() };
        }
        const maxEvents = NATIVE_MPF_OWNER_DEFAULT_CAPS.maxEvents;
        const maxOps = NATIVE_MPF_OWNER_DEFAULT_CAPS.maxOps;
        let totalOps = 0;
        for (const event of events) totalOps += event.length;
        if (events.length <= maxEvents && totalOps <= maxOps) {
          return await applyEventsChunk(baseRoot, events, readNodes);
        }
        const mergedNodes = new Map<NodeHash, StoredNode>();
        const allRoots: NodeHash[] = [];
        let root = baseRoot;
        const readWithMerged = makeMergedNodeReader(mergedNodes, readNodes);
        let chunkEvents: (readonly NativeMpfEventOp[])[] = [];
        let chunkOps = 0;
        const flush = async () => {
          if (chunkEvents.length === 0) return;
          const chunk = await applyEventsChunk(
            root,
            chunkEvents,
            readWithMerged,
          );
          root = chunk.root;
          allRoots.push(...chunk.roots);
          for (const [hash, node] of chunk.nodes) mergedNodes.set(hash, node);
          chunkEvents = [];
          chunkOps = 0;
        };
        for (const event of events) {
          if (event.length > maxOps) {
            await flush();
            const applied = await applyFlatOps(root, event, readWithMerged);
            root = applied.root;
            allRoots.push(root);
            for (const [hash, node] of applied.nodes)
              mergedNodes.set(hash, node);
            continue;
          }
          if (
            chunkEvents.length >= maxEvents ||
            chunkOps + event.length > maxOps
          ) {
            await flush();
          }
          chunkEvents.push(event);
          chunkOps += event.length;
        }
        await flush();
        return { root, roots: allRoots, nodes: mergedNodes };
      }),

    close: () =>
      exclusive(async () => {
        closed = true;
        const active = rpc;
        rpc = undefined;
        if (active !== undefined) {
          await active.close().catch(() => undefined);
        }
      }),
  };
};
