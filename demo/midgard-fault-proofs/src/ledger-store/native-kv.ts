import {
  classifyNativeMpfError,
  createNativeMpfBatchEngine,
  defaultNativeMpfOwnerBinaryPath,
  encodeReadMembership,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NativeKvClient,
  type NativeMpfBatchEngine,
  NativeMpfRootNotRetained,
  parsePromotionRecordsMap,
  rpcReadMembership,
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
import { admitSnapshot, collectUnheldReachable } from "./native-kv.admit.js";
import {
  acquireNativeKvLease,
  createNativeKvStorageHandle,
  type DetachedStagedOps,
  type NativeKvLedgerStorageHandle,
  type NativeKvLedgerStoreHandle,
  type OpenNativeKvLedgerStoreOptions,
  runFastKvApplyLocked,
  type StagedRef,
} from "./native-kv.helpers.js";
import { LedgerScratch } from "./scratch.js";
import type { NodeHash, OutRefHex, StoredNode } from "./storage.js";
import { exclusive, type LedgerAdoption, type LedgerStore } from "./store.js";

export type {
  NativeKvLedgerStorageHandle,
  NativeKvLedgerStoreHandle,
  OpenNativeKvLedgerStoreOptions,
};

/**
 * Opens a `LedgerStore` backed directly by the embedded Rust `fjall` binary KV
 * store (`architecture-g-owner --rpc --db <path>`), with Epoch GC and native
 * MPF witness generation.
 */
export const openNativeKvLedgerStore = (
  options: OpenNativeKvLedgerStoreOptions,
): NativeKvLedgerStoreHandle => {
  const lease = acquireNativeKvLease(options.path);
  const binaryPath = options.binaryPath ?? defaultNativeMpfOwnerBinaryPath();
  const manageOutputs = options.readOutputs === undefined;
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
      const root = await opened.durableRoot();
      if (root === undefined) {
        await opened.setRoot(EMPTY_LEDGER_ROOT);
        durableRoot = EMPTY_LEDGER_ROOT;
      } else {
        durableRoot = root;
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
    const kv = await ensureClient();
    const { bytes } = await kv.rpc.promotion(
      active.ref.handle.generationId,
      NATIVE_MPF_OWNER_DEFAULT_CAPS.promotionTimeoutMs,
    );
    const nodes = parsePromotionRecordsMap(bytes);
    active.ledger.overlay = {
      nodes,
      outputs: active.ref.outputs,
      parent: undefined,
      size: nodes.size + active.ref.outputs.size,
    };
    activeStaged = undefined;
    active.ledger.staged = undefined;
    active.ledger.detached = undefined;
    await kv.discard(active.ref.handle).catch(() => undefined);
  };

  const readStoredNodes = async (
    hashes: readonly NodeHash[],
  ): Promise<(StoredNode | undefined)[]> => {
    if (hashes.length === 0) return [];
    return await (await ensureClient()).readNodes(hashes);
  };

  const readStoredOutputs = async (
    outRefs: readonly OutRefHex[],
  ): Promise<(Buffer | undefined)[]> => {
    if (outRefs.length === 0) return [];
    if (options.readOutputs !== undefined) {
      return await options.readOutputs(outRefs);
    }
    return await (
      await ensureClient()
    ).getUtxos(outRefs.map((h) => Buffer.from(h, "hex")));
  };

  const source: LedgerSource = {
    node: async (hash) => (await readStoredNodes([hash]))[0],
    nodes: readStoredNodes,
    outputs: readStoredOutputs,
    readMembership: async (root, keys) => {
      try {
        return await rpcReadMembership(
          (await ensureClient()).rpc,
          encodeReadMembership(root, keys),
        );
      } catch (cause) {
        if (
          classifyNativeMpfError(cause, root) instanceof
          NativeMpfRootNotRetained
        )
          throw new LedgerNodeMissing(root);
        throw cause;
      }
    },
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

  const owner = new LedgerScratch(ensureClient, lock, manageOutputs);
  class NativeKvLedger extends LedgerValue {
    public staged: StagedRef | undefined;
    public detached: DetachedStagedOps | undefined;

    constructor(
      root: NodeHash,
      overlay: Overlay | undefined,
      staged?: StagedRef,
      detached?: DetachedStagedOps,
    ) {
      super(root, owner, overlay, source, lazyEngine);
      this.staged = staged;
      this.detached = detached;
    }

    public override async beforeAccess(): Promise<void> {
      if (this.staged !== undefined) {
        await lock(materializeStagedLocked);
        return;
      }
      const det = this.detached;
      if (det !== undefined && this.overlay === undefined) {
        await det.parent.beforeAccess();
        const res = await lazyEngine.applyEvents!(
          det.parent.root,
          det.eventOps,
          det.parent.readNodes,
        );
        this.overlay = {
          nodes: res.nodes,
          outputs: det.outputs,
          parent: det.parent.overlay,
          size: res.nodes.size + det.outputs.size,
        };
        this.detached = undefined;
      }
    }

    override async applySteps(
      steps: readonly (readonly LedgerMutation[])[],
    ): Promise<{ readonly ledger: Ledger; readonly roots: readonly string[] }> {
      if (steps.length === 0) return { ledger: this, roots: [] };
      const { eventOps, outputs } = await encodeStepOps(steps);
      let totalOps = 0;
      for (const ops of eventOps) totalOps += ops.length;
      if (totalOps === 0) {
        return { ledger: this, roots: steps.map(() => this.root) };
      }
      const singleChunk =
        steps.length <= NATIVE_MPF_OWNER_DEFAULT_CAPS.maxEvents &&
        totalOps <= NATIVE_MPF_OWNER_DEFAULT_CAPS.maxOps;
      if (
        this.overlay === undefined &&
        (this.staged !== undefined || this.detached === undefined)
      ) {
        const outcome = await lock(async () => {
          const kv = await ensureClient();
          const res = await runFastKvApplyLocked({
            kv,
            durableRoot,
            ledgerRoot: this.root,
            ledgerStaged: this.staged,
            isActiveStaged: activeStaged?.ledger === this,
            materializeActive: materializeStagedLocked,
            clearActiveOnMutatedFailure: () => {
              activeStaged = undefined;
              this.staged = undefined;
            },
            steps,
            eventOps,
            outputs,
            singleChunk,
          });
          if (res.kind !== "staged") return res;
          const next = new NativeKvLedger(
            res.ref.candidateRoot,
            undefined,
            res.ref,
            { parent: this, eventOps, outputs },
          );
          if (this.staged !== undefined) this.staged = undefined;
          activeStaged = { ledger: next, ref: res.ref };
          return { kind: "done" as const, ledger: next, roots: res.eventRoots };
        });
        if (outcome.kind === "same") {
          return { ledger: this, roots: outcome.eventRoots };
        }
        if (outcome.kind === "done") {
          return { ledger: outcome.ledger, roots: outcome.roots };
        }
        if (outcome.kind === "refused") {
          throw new LedgerMutationRefused(
            outcome.error.reason,
            Buffer.from(outcome.error.keyHex, "hex"),
            await this.findRefusedIndex(steps.flat(), outcome.error.keyHex),
          );
        }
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
    scratch: owner,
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
        const moveMarker = opts?.current ?? durableRoot === EMPTY_LEDGER_ROOT;
        await admitSnapshot({
          kv,
          engine: lazyEngine,
          entries,
          expectedRoot,
          durableRoot,
          moveMarker,
          manageOutputs,
        });
        if (moveMarker) durableRoot = expectedRoot;
        return new NativeKvLedger(expectedRoot, undefined);
      }),

    persist: async (ledger, opts) => {
      if (!(ledger instanceof LedgerValue) || ledger.owner !== owner) {
        throw new Error("persist: the ledger does not belong to this store");
      }
      if (
        ledger instanceof NativeKvLedger &&
        ledger.staged === undefined &&
        ledger.detached !== undefined
      ) {
        await ledger.beforeAccess();
      }
      const moveMarker = opts?.current === true;
      await lock(async () => {
        const kv = await ensureClient();
        if (
          opts?.current !== false &&
          ledger instanceof NativeKvLedger &&
          ledger.staged !== undefined &&
          activeStaged?.ledger === ledger &&
          ledger.staged.baseRoot === durableRoot
        ) {
          const staged = ledger.staged;
          if (manageOutputs && staged.outputs.size > 0) {
            await kv.putUtxos(
              [...staged.outputs].map(([k, v]) => [Buffer.from(k, "hex"), v]),
            );
          }
          await kv.promoteEpoch(staged.handle);
          activeStaged = undefined;
          ledger.staged = undefined;
          ledger.detached = undefined;
          durableRoot = staged.candidateRoot;
          return;
        }
        if (
          (moveMarker && durableRoot !== ledger.root) ||
          (ledger instanceof NativeKvLedger && ledger.staged !== undefined)
        ) {
          await materializeStagedLocked();
        }
        if (
          ledger.root === EMPTY_LEDGER_ROOT ||
          (await kv.hasRoot(ledger.root))
        ) {
          if (moveMarker && durableRoot !== ledger.root) {
            await kv.adoptRoot({
              root: ledger.root,
              nodes: new Map(),
              moveMarker: true,
            });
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
            await kv.adoptRoot({ root, nodes: new Map(), moveMarker: true });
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
        owner.revision++;
        if (durableRoot !== EMPTY_LEDGER_ROOT && !requested.has(durableRoot)) {
          // A canonical rewind discards newer roots. Use the owner's epoch
          // order, independent of the caller's order and any pinned side roots.
          const newTip =
            (await kv.listRetainedRoots()).find((root) =>
              requested.has(root),
            ) ?? EMPTY_LEDGER_ROOT;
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
    owner.revision++;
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

  const storage = createNativeKvStorageHandle({
    ensureClient,
    readStoredNodes,
    readStoredOutputs,
    close,
  });

  return Object.freeze({ store, storage, close });
};
