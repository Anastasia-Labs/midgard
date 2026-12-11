import { mkdirSync } from "node:fs";
import { dirname } from "node:path";

import {
  isSqliteMutexBusy,
  SqliteProcessMutex,
} from "@al-ft/midgard-core/sqlite-process-mutex";
import {
  createNativeMpfBatchEngine,
  defaultNativeMpfOwnerBinaryPath,
  encodeNativeMpfEventLog,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NativeKvClient,
  type NativeMpfBatchEngine,
  NativeMpfMutationRefused,
  NativeMpfRootNotRetained,
  parsePromotionRecordsMap,
} from "@al-ft/midgard-mpf-native";

import { EMPTY_LEDGER_ROOT, encodeStepOps } from "./engine.js";
import {
  LedgerMutationRefused,
  LedgerNodeMissing,
  LedgerNotRetained,
} from "./errors.js";
import {
  type Ledger,
  type LedgerApplyEngine,
  type LedgerMutation,
  type LedgerSource,
  LedgerValue,
  type Overlay,
  overlayNode,
  overlayOutput,
} from "./ledger.js";
import {
  admitFromEmptyKv,
  admitOffTipKv,
  collectUnheldReachable,
  exclusive,
  findMutationRefusalIndex,
  type NativeKvLedgerStorageHandle,
  type NativeKvLedgerStoreHandle,
  type OpenNativeKvLedgerStoreOptions,
  type StagedRef,
} from "./native-kv.helpers.js";
import type { NodeHash, OutRefHex, StoredNode } from "./storage.js";
import type { LedgerAdoption, LedgerStore } from "./store.js";

export type {
  NativeKvLedgerStorageHandle,
  NativeKvLedgerStoreHandle,
  OpenNativeKvLedgerStoreOptions,
};

const VERIFIED_HEAD_META_KEY = "verified_head";

/**
 * Opens a `LedgerStore` backed directly by the embedded Rust `fjall` binary KV
 * store (`architecture-g-owner --rpc --db <path>`), with Epoch GC and native
 * MPF witness generation.
 */
export const openNativeKvLedgerStore = (
  options: OpenNativeKvLedgerStoreOptions,
): NativeKvLedgerStoreHandle => {
  mkdirSync(dirname(options.path), { recursive: true });
  let lease: SqliteProcessMutex;
  try {
    lease = SqliteProcessMutex.acquire(`${options.path}.writer-lease`);
  } catch (error) {
    if (isSqliteMutexBusy(error)) {
      throw new Error(
        `ledger database ${options.path} is open in another process`,
      );
    }
    throw error;
  }

  const binaryPath = options.binaryPath ?? defaultNativeMpfOwnerBinaryPath();
  const manageOutputs = options.readOutputs === undefined;
  const owner = {};
  const lock = exclusive();

  let client: NativeKvClient | undefined;
  let opening: Promise<NativeKvClient> | undefined;
  let fallbackEngine: NativeMpfBatchEngine | undefined;
  let durableRoot: NodeHash = EMPTY_LEDGER_ROOT;
  let closed = false;
  let activeStaged: { ledger: NativeKvLedger; ref: StagedRef } | undefined;

  const ensureClient = async (): Promise<NativeKvClient> => {
    if (closed) throw new Error("Native KV ledger store is closed");
    if (client !== undefined && !client.isClosed) return client;
    if (opening !== undefined) return await opening;
    opening = (async () => {
      const opened = await NativeKvClient.open({
        dbPath: options.path,
        binaryPath,
        ...(options.binarySha256 === undefined
          ? {}
          : { binarySha256: options.binarySha256 }),
        ...(options.nodeCacheBytes === undefined
          ? {}
          : { nodeCacheBytes: options.nodeCacheBytes }),
      });
      const stats = await opened.storeStats();
      if (stats.durableRoot === undefined) {
        await opened.setRoot(EMPTY_LEDGER_ROOT);
        durableRoot = EMPTY_LEDGER_ROOT;
      } else {
        durableRoot = stats.durableRoot;
      }
      client = opened;
      return opened;
    })().finally(() => {
      opening = undefined;
    });
    return await opening;
  };

  const ensureFallbackEngine = (): NativeMpfBatchEngine => {
    fallbackEngine ??= createNativeMpfBatchEngine({
      binaryPath,
      ...(options.binarySha256 === undefined
        ? {}
        : { binarySha256: options.binarySha256 }),
      ...(options.nodeCacheBytes === undefined
        ? {}
        : { nodeCacheBytes: options.nodeCacheBytes }),
    });
    return fallbackEngine;
  };

  const materializeStagedLocked = async (): Promise<void> => {
    const active = activeStaged;
    if (active === undefined) return;
    activeStaged = undefined;
    active.ledger.staged = undefined;
    const kv = await ensureClient();
    const { bytes } = await kv.rpc.promotion(
      active.ref.handle.generationId,
      NATIVE_MPF_OWNER_DEFAULT_CAPS.promotionTimeoutMs,
    );
    const nodes = parsePromotionRecordsMap(bytes);
    await kv.discard(active.ref.handle).catch(() => undefined);
    active.ledger.overlay = {
      nodes,
      outputs: active.ref.outputs,
      parent: undefined,
      size: nodes.size + active.ref.outputs.size,
    };
  };

  const readStoredNodes = async (
    hashes: readonly NodeHash[],
  ): Promise<(StoredNode | undefined)[]> => {
    if (hashes.length === 0) return [];
    const kv = await ensureClient();
    return await kv.readNodes(hashes);
  };

  const readStoredOutputs = async (
    outRefs: readonly OutRefHex[],
  ): Promise<(Buffer | undefined)[]> => {
    if (outRefs.length === 0) return [];
    if (options.readOutputs !== undefined) {
      return await options.readOutputs(outRefs);
    }
    const kv = await ensureClient();
    return await kv.getUtxos(outRefs.map((h) => Buffer.from(h, "hex")));
  };

  const source: LedgerSource = {
    node: async (hash) => (await readStoredNodes([hash]))[0],
    nodes: readStoredNodes,
    outputs: readStoredOutputs,
    proveWitness: async (root, key, mode) => {
      const kv = await ensureClient();
      try {
        return (await kv.proveWitness(root, key, mode)).proofCbor;
      } catch (error) {
        if (error instanceof NativeMpfRootNotRetained) {
          throw new LedgerNodeMissing(root);
        }
        throw error;
      }
    },
  };

  const lazyEngine: LedgerApplyEngine = {
    apply: (baseRoot, ops, readNodes) =>
      ensureFallbackEngine().apply(baseRoot, ops, readNodes),
    applyEvents: (baseRoot, events, readNodes) =>
      ensureFallbackEngine().applyEvents(baseRoot, events, readNodes),
  };

  class NativeKvLedger extends LedgerValue {
    public staged: StagedRef | undefined;

    constructor(
      root: NodeHash,
      overlay: Overlay | undefined,
      staged?: StagedRef,
    ) {
      super(root, owner, overlay, source, lazyEngine);
      this.staged = staged;
    }

    protected override async beforeAccess(): Promise<void> {
      if (this.staged !== undefined) await lock(materializeStagedLocked);
    }

    override async applySteps(
      steps: readonly (readonly LedgerMutation[])[],
    ): Promise<{ readonly ledger: Ledger; readonly roots: readonly string[] }> {
      if (steps.length === 0) return { ledger: this, roots: [] };
      const { eventOps, outputs } = encodeStepOps(steps);
      let totalOps = 0;
      for (const ops of eventOps) totalOps += ops.length;
      if (totalOps === 0) {
        return { ledger: this, roots: steps.map(() => this.root) };
      }
      if (
        this.overlay === undefined &&
        this.staged === undefined &&
        steps.length <= NATIVE_MPF_OWNER_DEFAULT_CAPS.maxEvents &&
        totalOps <= NATIVE_MPF_OWNER_DEFAULT_CAPS.maxOps
      ) {
        const fast = await lock(async () => {
          const kv = await ensureClient();
          if (this.root !== durableRoot) return undefined;
          await materializeStagedLocked();
          const handle = await kv.fork(durableRoot);
          try {
            const applied = await kv.applyEvents(
              handle,
              encodeNativeMpfEventLog(durableRoot, eventOps),
            );
            if (applied.candidateRoot === this.root) {
              await kv.discard(handle).catch(() => undefined);
              return { ledger: this as Ledger, roots: applied.eventRoots };
            }
            const ref: StagedRef = {
              handle,
              baseRoot: durableRoot,
              candidateRoot: applied.candidateRoot,
              outputs,
            };
            const next = new NativeKvLedger(
              applied.candidateRoot,
              undefined,
              ref,
            );
            activeStaged = { ledger: next, ref };
            return { ledger: next as Ledger, roots: applied.eventRoots };
          } catch (error) {
            await kv.discard(handle).catch(() => undefined);
            if (error instanceof NativeMpfMutationRefused) {
              throw new LedgerMutationRefused(
                error.reason,
                Buffer.from(error.keyHex, "hex"),
                await findMutationRefusalIndex(
                  this,
                  steps.flat(),
                  error.keyHex,
                ),
              );
            }
            throw error;
          }
        });
        if (fast !== undefined) return fast;
      }
      await this.beforeAccess();
      const res = await super.applySteps(steps);
      return {
        ledger: new NativeKvLedger(
          res.ledger.root,
          (res.ledger as LedgerValue).overlay,
        ),
        roots: res.roots,
      };
    }

    override async apply(
      mutations: readonly LedgerMutation[],
    ): Promise<Ledger> {
      if (mutations.length === 0) return this;
      return (await this.applySteps([mutations])).ledger;
    }
  }

  const store: LedgerStore = {
    at: async (root) => {
      if (root === EMPTY_LEDGER_ROOT) {
        return new NativeKvLedger(EMPTY_LEDGER_ROOT, undefined);
      }
      const kv = await ensureClient();
      if (!(await kv.hasRoot(root))) throw new LedgerNotRetained(root);
      return new NativeKvLedger(root, undefined);
    },

    admit: (entries, expectedRoot, opts) =>
      lock(async () => {
        const kv = await ensureClient();
        await materializeStagedLocked();
        if (durableRoot === EMPTY_LEDGER_ROOT) {
          const root = await admitFromEmptyKv(
            kv,
            entries,
            expectedRoot,
            manageOutputs,
          );
          durableRoot = root;
          return new NativeKvLedger(root, undefined);
        }
        const res = await admitOffTipKv({
          kv,
          engine: ensureFallbackEngine(),
          entries,
          expectedRoot,
          durableRoot,
          moveMarker: opts?.current === true,
          manageOutputs,
          readStoredNodes,
          readStoredOutputs,
        });
        durableRoot = res.durableRoot;
        return new NativeKvLedger(res.root, undefined);
      }),

    persist: async (ledger, opts) => {
      if (!(ledger instanceof LedgerValue) || ledger.owner !== owner) {
        throw new Error("persist: the ledger does not belong to this store");
      }
      const moveMarker = opts?.current === true;
      await lock(async () => {
        const kv = await ensureClient();
        if (
          ledger instanceof NativeKvLedger &&
          ledger.staged !== undefined &&
          activeStaged?.ledger === ledger &&
          ledger.staged.baseRoot === durableRoot
        ) {
          const staged = ledger.staged;
          activeStaged = undefined;
          ledger.staged = undefined;
          if (manageOutputs && staged.outputs.size > 0) {
            await kv.putUtxos(
              [...staged.outputs].map(([k, v]) => [Buffer.from(k, "hex"), v]),
            );
          }
          await kv.promoteEpoch(staged.handle);
          durableRoot = staged.candidateRoot;
          return;
        }
        if (ledger instanceof NativeKvLedger && ledger.staged !== undefined) {
          await materializeStagedLocked();
        }
        if (
          ledger.root === EMPTY_LEDGER_ROOT ||
          (await kv.hasRoot(ledger.root))
        ) {
          if (moveMarker && durableRoot !== ledger.root) {
            await kv.rewindToRoot({ targetRoot: ledger.root });
            durableRoot = ledger.root;
          }
          return;
        }
        const { nodes, utxos } = await collectUnheldReachable(
          ledger.root,
          readStoredNodes,
          readStoredOutputs,
          (h) => overlayNode(ledger.overlay, h),
          (o) => overlayOutput(ledger.overlay, o),
          manageOutputs,
        );
        await kv.adoptRoot({ root: ledger.root, nodes, utxos, moveMarker });
        if (moveMarker) durableRoot = ledger.root;
      });
    },

    adopt: async (root, input: LedgerAdoption) => {
      await lock(async () => {
        const kv = await ensureClient();
        await materializeStagedLocked();
        if (root === EMPTY_LEDGER_ROOT || (await kv.hasRoot(root))) {
          if (durableRoot !== root) {
            await kv.rewindToRoot({ targetRoot: root });
            durableRoot = root;
          }
          return;
        }
        const { nodes, utxos } = await collectUnheldReachable(
          root,
          readStoredNodes,
          readStoredOutputs,
          (h) => input.nodes.get(h),
          (o) => input.outputs?.get(o),
          manageOutputs,
        );
        await kv.adoptRoot({ root, nodes, utxos, moveMarker: true });
        durableRoot = root;
      });
    },

    retain: async (roots) => {
      const requested = new Set(roots);
      return await lock(async () => {
        const kv = await ensureClient();
        await materializeStagedLocked();
        if (durableRoot !== EMPTY_LEDGER_ROOT && !requested.has(durableRoot)) {
          let newTip: NodeHash = EMPTY_LEDGER_ROOT;
          for (const candidate of requested) {
            if (
              candidate !== EMPTY_LEDGER_ROOT &&
              (await kv.hasRoot(candidate))
            ) {
              newTip = candidate;
              break;
            }
          }
          await kv.rewindToRoot({ targetRoot: newTip });
          durableRoot = newTip;
        }
        const res = await kv.retainRoots(requested);
        return { notRetained: new Set(res.notRetained) };
      });
    },
  };

  const close = async (): Promise<void> => {
    if (closed) return;
    closed = true;
    try {
      await lock(async () => {
        const active = client ?? (await opening?.catch(() => undefined));
        client = undefined;
        activeStaged = undefined;
        await active?.close().catch(() => undefined);
        const fb = fallbackEngine;
        fallbackEngine = undefined;
        await fb?.close().catch(() => undefined);
      });
    } finally {
      lease.close();
    }
  };

  const storage: NativeKvLedgerStorageHandle = {
    verifiedHead: {
      read: async () =>
        (
          await (await ensureClient()).getMeta(VERIFIED_HEAD_META_KEY)
        )?.toString("hex"),
      write: async (headerHash) => {
        await (
          await ensureClient()
        ).setMeta(VERIFIED_HEAD_META_KEY, Buffer.from(headerHash, "hex"));
      },
    },
    counts: async () => {
      const stats = await (await ensureClient()).storeStats();
      return {
        nodes: stats.nodeCount,
        outputs: 0,
        roots: stats.retainedRootCount,
        nodeRefs: stats.nodeCount,
        outputRefs: 0,
        dead: 0,
      };
    },
    readNodes: readStoredNodes,
    readOutputs: readStoredOutputs,
    retainedRoots: async () => await (await ensureClient()).listRetainedRoots(),
    close,
  };

  return Object.freeze({ store, storage, close });
};
