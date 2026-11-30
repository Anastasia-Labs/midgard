import { timingSafeEqual } from "node:crypto";

import { midgardBlake2b256 } from "@al-ft/midgard-core/codec/hash";

import {
  computeBinarySha256,
  defaultNativeMpfOwnerBinaryPath,
  type NativeChildRpc,
  setChildRoot,
  startNativeChild,
} from "./child-rpc.js";
import {
  encodeNativeMpfEventLog,
  EVENT_LOG_DIGEST_DOMAIN,
  PROMOTION_DIGEST_DOMAIN,
} from "./event-log.js";
import {
  encodeTrustedStoredNodeRecord,
  parsePromotionRecords,
} from "./node-codec.js";
import {
  assertNativeMpfHashHex,
  HASH_BYTES,
  NATIVE_MPF_APPLY_MAX_NODE_ROUNDS,
  NATIVE_MPF_EMPTY_ROOT,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NATIVE_MPF_OWNER_NODE_CACHE_BYTES,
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

export type NativeMpfBatchEngineOptions = {
  /** Path to `architecture-g-owner`; defaults to this package's release binary. */
  readonly binaryPath?: string;
  /** Expected lowercase SHA-256 of the binary; computed once if omitted. */
  readonly binarySha256?: string;
  /** Child node cache budget in bytes (default 256 MiB). */
  readonly nodeCacheBytes?: number;
  readonly maxFrameBytes?: number;
  readonly maxChunkBytes?: number;
  readonly requestTimeoutMs?: number;
};

export type NativeMpfBatchApplyResult = {
  readonly root: NodeHash;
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

const verifyPromotionEnd = (
  payload: Buffer,
  generationId: Uint8Array,
  baseRoot: string,
  candidateRoot: string,
  recordBytes: Buffer,
  recordCount: number,
): void => {
  if (
    payload.byteLength !== 116 ||
    !timingSafeEqual(payload.subarray(0, 16), Buffer.from(generationId)) ||
    payload.subarray(16, 48).toString("hex") !== baseRoot ||
    payload.subarray(48, 80).toString("hex") !== candidateRoot ||
    payload.readUInt32LE(80) !== recordCount
  ) {
    throw new Error("Native MPF PromotionEnd metadata mismatch");
  }
  const expectedDigest = midgardBlake2b256([
    PROMOTION_DIGEST_DOMAIN,
    Buffer.from(baseRoot, "hex"),
    Buffer.from(candidateRoot, "hex"),
    recordBytes,
  ]);
  if (!timingSafeEqual(payload.subarray(84, 116), expectedDigest)) {
    throw new Error("Native MPF PromotionEnd digest mismatch");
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
  const nodeCacheBytes =
    options.nodeCacheBytes ??
    Math.min(256 * 1024 * 1024, NATIVE_MPF_OWNER_NODE_CACHE_BYTES);
  const maxFrameBytes =
    options.maxFrameBytes ?? NATIVE_MPF_OWNER_DEFAULT_CAPS.maxFrameBytes;
  const maxChunkBytes =
    options.maxChunkBytes ?? NATIVE_MPF_OWNER_DEFAULT_CAPS.maxChunkBytes;
  const requestTimeoutMs =
    options.requestTimeoutMs ?? NATIVE_MPF_OWNER_DEFAULT_CAPS.requestTimeoutMs;

  let resolvedSha256: string | undefined = options.binarySha256;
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
    resolvedSha256 ??= await computeBinarySha256(binaryPath);
    rpc = await startNativeChild({
      options: {
        binaryPath,
        binarySha256: resolvedSha256,
        maxFrameBytes,
        requestTimeoutMs,
        nodeCacheBytes,
      },
      root,
    });
    currentRoot = root;
    return rpc;
  };

  const applyOneChunk = async (
    baseRoot: NodeHash,
    ops: readonly NativeMpfEventOp[],
    readNodes: (
      hashes: readonly NodeHash[],
    ) => Promise<(StoredNode | undefined)[]>,
  ): Promise<NativeMpfBatchApplyResult> => {
    assertNativeMpfHashHex(baseRoot, "baseRoot");
    if (ops.length === 0) return { root: baseRoot, nodes: new Map() };
    const child = await ensureChild(baseRoot);
    const forked = await child.request(
      NativeMpfRpcKind.Fork,
      Buffer.from(baseRoot, "hex"),
      new Set([NativeMpfRpcKind.Forked]),
    );
    const forkPayload = Buffer.from(forked.payload);
    if (
      forkPayload.length !== 48 ||
      forkPayload.subarray(16).toString("hex") !== baseRoot
    ) {
      throw new Error("Native MPF Forked payload is invalid");
    }
    const generationId = Buffer.from(forkPayload.subarray(0, 16));
    let completed = false;
    try {
      const log = encodeNativeMpfEventLog(baseRoot, [ops]);
      const applyRequest = Buffer.concat([generationId, log]);
      let appliedPayload: Buffer | undefined;
      for (let round = 0; ; round += 1) {
        const response = await child.request(
          NativeMpfRpcKind.ApplyEvents,
          applyRequest,
          new Set([NativeMpfRpcKind.Applied, NativeMpfRpcKind.NeedNodes]),
          false,
          NATIVE_MPF_OWNER_DEFAULT_CAPS.applyTimeoutMs,
        );
        if (response.kind === NativeMpfRpcKind.Applied) {
          appliedPayload = Buffer.from(response.payload);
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
            new Set([NativeMpfRpcKind.NodesProvided]),
          );
          if (decodeNodesProvided(ack.payload) !== frame.count) {
            throw new Error("Native MPF NodesProvided count mismatch");
          }
        }
      }

      if (
        appliedPayload.length !== 84 + HASH_BYTES + 16 ||
        !timingSafeEqual(appliedPayload.subarray(0, 16), generationId) ||
        appliedPayload.readUInt32LE(80) !== 1
      ) {
        throw new Error("Native MPF Applied payload is invalid");
      }
      const candidateRoot = appliedPayload.subarray(16, 48).toString("hex");
      assertNativeMpfHashHex(candidateRoot, "candidateRoot");
      const expectedDigest = midgardBlake2b256([EVENT_LOG_DIGEST_DOMAIN, log]);
      if (!timingSafeEqual(appliedPayload.subarray(48, 80), expectedDigest)) {
        throw new Error("Native MPF Applied event-log digest mismatch");
      }

      const { frame: endFrame, bytes: recordBytes } = await child.promotion(
        generationId,
        NATIVE_MPF_OWNER_DEFAULT_CAPS.promotionTimeoutMs,
      );
      const records = parsePromotionRecords(recordBytes);
      verifyPromotionEnd(
        Buffer.from(endFrame.payload),
        generationId,
        baseRoot,
        candidateRoot,
        recordBytes,
        records.length,
      );

      const committed = await child.request(
        NativeMpfRpcKind.PromotionCommitted,
        generationId,
        new Set([NativeMpfRpcKind.PromotionCommitted]),
      );
      if (Buffer.from(committed.payload).toString("hex") !== candidateRoot) {
        throw new Error("Native MPF PromotionCommitted root mismatch");
      }
      currentRoot = candidateRoot;
      completed = true;

      const nodes = new Map<NodeHash, StoredNode>();
      for (const record of records) {
        nodes.set(record.hashHex, record.stored);
      }
      return { root: candidateRoot, nodes };
    } catch (error) {
      if (!completed && !child.isClosed) {
        await child
          .request(
            NativeMpfRpcKind.Discard,
            generationId,
            new Set([NativeMpfRpcKind.Discarded]),
          )
          .catch(() => undefined);
      }
      throw classifyApplyError(error);
    }
  };

  return {
    apply: (baseRoot, ops, readNodes) =>
      exclusive(async () => {
        const maxOps = NATIVE_MPF_OWNER_DEFAULT_CAPS.maxOps;
        if (ops.length <= maxOps) {
          return await applyOneChunk(baseRoot, ops, readNodes);
        }
        const mergedNodes = new Map<NodeHash, StoredNode>();
        let root = baseRoot;
        const readWithMerged = async (
          hashes: readonly NodeHash[],
        ): Promise<(StoredNode | undefined)[]> => {
          const out = hashes.map((hash) => mergedNodes.get(hash));
          const missing = hashes.filter((_, index) => out[index] === undefined);
          if (missing.length === 0) return out;
          const fetched = await readNodes(missing);
          let cursor = 0;
          return out.map((node) => node ?? fetched[cursor++]);
        };
        for (let start = 0; start < ops.length; start += maxOps) {
          const chunk = await applyOneChunk(
            root,
            ops.slice(start, start + maxOps),
            readWithMerged,
          );
          root = chunk.root;
          for (const [hash, node] of chunk.nodes) mergedNodes.set(hash, node);
        }
        return { root, nodes: mergedNodes };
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
