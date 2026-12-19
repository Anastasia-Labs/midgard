import {
  EMPTY_LEDGER_ROOT,
  LedgerNotRetained,
  type LedgerStore,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import * as SDK from "@al-ft/midgard-sdk/core";

import { createWatcherLedgerSnapshotBootstrap } from "./da/ledger-snapshot-bootstrap.js";
import {
  type EagerLandedTipDriver,
  type EagerLandedTipHandlers,
  type EagerLandedTipSyncResult,
  hashBlockHeader,
  replayCanonicalBlock,
  type ReplicaAppliedBlock,
  type ReplicaCanonicalChainState,
  type ReplicaChainSource,
  type ReplicaConfirmedAnchor,
  type ReplicaHeadLevel,
  type ReplicaHeadLevelChange,
  type ReplicaScriptVerificationMode,
  type ReplicaTrackedTip,
} from "./landed-tip-replay.js";

type MutableTrackedBlock = {
  readonly headerHash: string;
  readonly prevHeaderHash: string;
  readonly utxosRoot: string;
  headLevel: ReplicaHeadLevel;
};

/**
 * Eager landed-tip replay driver shared by `mg-node` and verification tooling.
 * Advances on every L1 state-queue append, tracks explicit `landed -> safe ->
 * merged -> final` head levels, trims finalized history and prunes unreferenced
 * `LedgerStore` roots, supports both full parallel Rust UPLC and optimistic
 * script verification, emits net per-block UTxO deltas and atomic rollback
 * notifications, and supports snapshot bootstrap past expired DA payloads.
 */
export const createEagerLandedTipDriver = (
  input: Readonly<{
    store: LedgerStore;
    source: ReplicaChainSource;
    verifyScripts?: ReplicaScriptVerificationMode;
    /** Optional persisted chain tip/history restored on startup to resume without re-bootstrapping. */
    initialChain?: readonly ReplicaTrackedTip[];
    handlers?: EagerLandedTipHandlers;
    packageName?: string;
    log?: (line: string) => void;
  }>,
): EagerLandedTipDriver => {
  const verifyScripts: ReplicaScriptVerificationMode =
    input.verifyScripts ?? "full";
  const handlers = input.handlers ?? {};
  const snapshotBootstrap = createWatcherLedgerSnapshotBootstrap({
    store: input.store,
    ...(input.packageName === undefined
      ? {}
      : { packageName: input.packageName }),
    ...(input.log === undefined ? {} : { log: input.log }),
  });

  let applied: MutableTrackedBlock[] = (input.initialChain ?? []).map((b) => ({
    ...b,
  }));
  let lastSyncedEpoch = input.source.epoch();
  let syncTail: Promise<unknown> = Promise.resolve();

  const currentTip = (): ReplicaTrackedTip | undefined => {
    const tail = applied[applied.length - 1];
    return tail === undefined ? undefined : { ...tail };
  };

  const retainActiveRoots = async (): Promise<void> => {
    const roots = new Set<string>();
    for (const entry of applied) roots.add(entry.utxosRoot);
    await input.store.retain(roots);
  };

  const recordApplied = async (block: ReplicaAppliedBlock): Promise<void> => {
    await handlers.onBlockApplied?.(block);
    applied.push({
      headerHash: block.headerHash,
      prevHeaderHash: block.prevHeaderHash,
      utxosRoot: block.header.utxosRoot,
      headLevel: block.headLevel,
    });
  };

  const rollbackTo = async (
    keepIndex: number,
    startEpoch: number,
  ): Promise<number> => {
    if (keepIndex >= applied.length - 1) return 0;
    const rolledBack = applied
      .slice(keepIndex + 1)
      .reverse()
      .map((b) => b.headerHash);
    const to = applied[keepIndex]!;
    await handlers.onRollback?.({
      toHeaderHash: to.headerHash,
      toUtxosRoot: to.utxosRoot,
      rolledBackHeaders: rolledBack,
      reason: startEpoch !== lastSyncedEpoch ? "reorg" : "header_removed",
    });
    applied.length = keepIndex + 1;
    // Rewind the native owner before replay opens a replacement fork.
    await retainActiveRoots();
    return rolledBack.length;
  };

  const adoptRetainedAnchor = async (
    headerHash: string,
    utxosRoot: string,
    headLevel: "merged" | "final",
  ): Promise<boolean> => {
    const ledger = await input.store.at(utxosRoot).catch((error: unknown) => {
      if (error instanceof LedgerNotRetained) return undefined;
      throw error;
    });
    if (ledger === undefined) return false;
    const anchor = { headerHash, utxosRoot, headLevel };
    await handlers.onSnapshotBootstrapped?.({ ...anchor, ledger });
    applied = [{ ...anchor, prevHeaderHash: SDK.GENESIS_HEADER_HASH }];
    return true;
  };

  /**
   * Walks merged blocks from `confirmed.headerHash` back to a tracked ancestor
   * in `applied` (preferred), a retained root in `store`, or genesis, then
   * replays forward to `confirmed`.
   */
  const deriveConfirmedByReplay = async (
    confirmed: ReplicaConfirmedAnchor,
    startEpoch: number,
    from: "tracked" | "retained",
  ): Promise<
    | { readonly kind: "ok"; readonly rolledBackCount: number }
    | { readonly kind: "rewound" }
    | { readonly kind: "unavailable" }
  > => {
    const tracked =
      from === "tracked"
        ? new Map(applied.map((entry, idx) => [entry.headerHash, idx]))
        : undefined;
    const chain: { headerHash: string; header: SDK.Header }[] = [];
    let { headerHash, utxosRoot } = confirmed;
    let rolledBackCount = 0;
    for (;;) {
      const genesis = headerHash === SDK.GENESIS_HEADER_HASH;
      if (tracked) {
        const idx = tracked.get(headerHash);
        if (idx !== undefined && applied[idx]!.utxosRoot === utxosRoot) {
          rolledBackCount = await rollbackTo(idx, startEpoch);
          break;
        }
      } else {
        // Seed both stores from the same ancestor. Applying only the later
        // deltas would omit any of its outputs that remain unspent.
        const level =
          genesis || (chain.length === 0 && confirmed.isFinal)
            ? "final"
            : "merged";
        if (
          await adoptRetainedAnchor(
            headerHash,
            genesis ? EMPTY_LEDGER_ROOT : utxosRoot,
            level,
          )
        )
          break;
      }
      if (genesis) return { kind: "unavailable" };
      const header = await input.source.headerAt(headerHash);
      if (header === undefined) return { kind: "unavailable" };
      if ((await hashBlockHeader(header)) !== headerHash) {
        throw new Error(`header served for ${headerHash} hash mismatch`);
      }
      if (header.utxosRoot !== utxosRoot) return { kind: "unavailable" };
      chain.push({ headerHash, header });
      headerHash = header.prevHeaderHash;
      utxosRoot = header.prevUtxosRoot;
    }

    for (const { headerHash, header } of chain.reverse()) {
      const step = await replayCanonicalBlock({
        store: input.store,
        source: input.source,
        verifyScripts,
        block: {
          headerHash,
          prevHeaderHash: header.prevHeaderHash,
          header,
          blockTimeMs: Number(header.endTime),
          anchorSlot: 0,
          anchorHeight: 0,
          headLevel: "safe",
        },
        parentRoot: header.prevUtxosRoot,
        startEpoch,
      });
      if (step.kind === "rewound") return { kind: "rewound" };
      if (step.kind === "pending") return { kind: "unavailable" };
      if (step.kind === "refused") {
        await handlers.onBlockRefused?.(step.refusal);
        return { kind: "unavailable" };
      }
      // Reconcile finality after replay so the projection prunes undo even
      // when a cold start catches up directly to an already-final block.
      await recordApplied({ ...step.applied, headLevel: "merged" });
    }
    return { kind: "ok", rolledBackCount };
  };

  const initializeAtConfirmed = async (
    canonical: ReplicaCanonicalChainState,
    startEpoch: number,
  ): Promise<"ready" | "pending" | "rewound"> => {
    const { confirmed } = canonical;
    const replayed = await deriveConfirmedByReplay(
      confirmed,
      startEpoch,
      "retained",
    );
    if (replayed.kind === "rewound") return "rewound";
    if (replayed.kind === "ok") {
      await reconcileLevelsAndTrim(applied.length - 1, canonical);
      return "ready";
    }

    const peers = input.source.snapshotPeers?.() ?? [];
    if (peers.length > 0) {
      const bootstrapped = await snapshotBootstrap(peers, confirmed.utxosRoot);
      if (input.source.epoch() !== startEpoch) return "rewound";
      if (
        bootstrapped &&
        (await adoptRetainedAnchor(
          confirmed.headerHash,
          confirmed.utxosRoot,
          confirmed.isFinal ? "final" : "merged",
        ))
      )
        return "ready";
    }
    return "pending";
  };

  const reconcileLevelsAndTrim = async (
    confirmedIdx: number,
    canonical: ReplicaCanonicalChainState,
  ): Promise<boolean> => {
    const { confirmed, finalAnchor, queue } = canonical;
    const finalIdx = confirmed.isFinal
      ? confirmedIdx
      : finalAnchor === undefined
        ? -1
        : applied.findIndex(
            (entry, i) =>
              i <= confirmedIdx &&
              entry.headerHash === finalAnchor.headerHash &&
              entry.utxosRoot === finalAnchor.utxosRoot,
          );
    const levelChanges: ReplicaHeadLevelChange[] = [];
    const changed: MutableTrackedBlock[] = [];
    for (let i = 0; i < applied.length; i += 1) {
      const entry = applied[i]!;
      const headLevel =
        i <= finalIdx
          ? "final"
          : i <= confirmedIdx
            ? "merged"
            : queue[i - confirmedIdx - 1]!.headLevel;
      // A rollback can undo a merge or safe depth without removing the
      // header from the queue. Only finality survives every admitted rewind.
      if (entry.headLevel !== "final" && entry.headLevel !== headLevel) {
        changed.push(entry);
        levelChanges.push({ headerHash: entry.headerHash, headLevel });
      }
    }
    if (levelChanges.length > 0) {
      await handlers.onHeadLevelsChanged?.(levelChanges);
      changed.forEach((entry, i) => {
        entry.headLevel = levelChanges[i]!.headLevel;
      });
    }
    // Trim finalized history strictly below the latest final anchor so memory
    // and LedgerStore stay bounded.
    if (finalIdx > 0) {
      applied = applied.slice(finalIdx);
      return true;
    }
    return false;
  };

  const reconcileTracked = async (
    canonical: ReplicaCanonicalChainState,
    startEpoch: number,
  ): Promise<
    | {
        readonly kind: "ok";
        readonly rolledBackCount: number;
        readonly pruned: boolean;
      }
    | { readonly kind: "rewound" }
    | { readonly kind: "pending" }
  > => {
    const confirmedIdx = applied.findIndex(
      (b) =>
        b.headerHash === canonical.confirmed.headerHash &&
        b.utxosRoot === canonical.confirmed.utxosRoot,
    );
    if (confirmedIdx >= 0) {
      let keepIndex = confirmedIdx;
      for (
        let offset = 0;
        confirmedIdx + 1 + offset < applied.length &&
        offset < canonical.queue.length;
        offset += 1
      ) {
        const existing = applied[confirmedIdx + 1 + offset]!;
        const expected = canonical.queue[offset]!;
        if (
          existing.headerHash !== expected.headerHash ||
          existing.prevHeaderHash !== expected.prevHeaderHash ||
          existing.utxosRoot !== expected.header.utxosRoot
        ) {
          break;
        }
        keepIndex = confirmedIdx + 1 + offset;
      }
      const rolledBackCount = await rollbackTo(keepIndex, startEpoch);
      const trimmed = await reconcileLevelsAndTrim(confirmedIdx, canonical);
      return {
        kind: "ok",
        rolledBackCount,
        pruned: trimmed,
      };
    }

    // Confirmed root moved outside our tracked chain: try deriving forward from
    // an existing tracked ancestor first (normal merge catch-up or shallow reorg).
    const derived = await deriveConfirmedByReplay(
      canonical.confirmed,
      startEpoch,
      "tracked",
    );
    if (derived.kind === "rewound") return { kind: "rewound" };
    if (derived.kind === "ok") {
      const newConfirmedIdx = applied.length - 1;
      const trimmed = await reconcileLevelsAndTrim(newConfirmedIdx, canonical);
      return {
        kind: "ok",
        rolledBackCount: derived.rolledBackCount,
        pruned: trimmed,
      };
    }

    // Completely disjoint or past DA retention: reset and re-bootstrap at confirmed.
    const init = await initializeAtConfirmed(canonical, startEpoch);
    if (init === "rewound") return { kind: "rewound" };
    if (init === "pending") return { kind: "pending" };
    return { kind: "ok", rolledBackCount: 0, pruned: true };
  };

  const syncOnce = async (): Promise<EagerLandedTipSyncResult> => {
    const startEpoch = input.source.epoch();
    const canonical = await input.source.readCanonicalState();
    if (canonical === undefined) return { status: "unready" };
    if (input.source.epoch() !== startEpoch) return { status: "rewound" };

    let rolledBackCount = 0;
    let shouldRetain = false;
    if (applied.length === 0) {
      const init = await initializeAtConfirmed(canonical, startEpoch);
      if (init === "rewound") return { status: "rewound" };
      if (init === "pending") {
        return {
          status: "pending",
          waitingForHeaderHash: canonical.confirmed.headerHash,
        };
      }
      shouldRetain = true;
    } else {
      const reconciled = await reconcileTracked(canonical, startEpoch);
      if (reconciled.kind === "rewound") return { status: "rewound" };
      if (reconciled.kind === "pending") {
        return {
          status: "pending",
          waitingForHeaderHash: canonical.confirmed.headerHash,
        };
      }
      rolledBackCount = reconciled.rolledBackCount;
      shouldRetain = reconciled.pruned;
    }

    const tip = applied[applied.length - 1]!;
    let startIndex = 0;
    if (tip.headerHash !== canonical.confirmed.headerHash) {
      const idx = canonical.queue.findIndex(
        (q) => q.headerHash === tip.headerHash,
      );
      if (idx < 0) {
        return {
          status: "pending",
          waitingForHeaderHash: canonical.confirmed.headerHash,
          tip: currentTip(),
        };
      }
      startIndex = idx + 1;
    }

    let appliedCount = 0;
    for (let i = startIndex; i < canonical.queue.length; i += 1) {
      const block = canonical.queue[i]!;
      const parent = applied[applied.length - 1]!;
      const step = await replayCanonicalBlock({
        store: input.store,
        source: input.source,
        verifyScripts,
        block,
        parentRoot: parent.utxosRoot,
        startEpoch,
      });
      if (step.kind === "rewound") return { status: "rewound" };
      if (step.kind === "pending") {
        if (shouldRetain) await retainActiveRoots();
        lastSyncedEpoch = startEpoch;
        return {
          status: "pending",
          waitingForHeaderHash: block.headerHash,
          tip: currentTip(),
        };
      }
      if (step.kind === "refused") {
        await handlers.onBlockRefused?.(step.refusal);
        if (shouldRetain) await retainActiveRoots();
        lastSyncedEpoch = startEpoch;
        return {
          status: "refused",
          refusal: step.refusal,
          tip: currentTip(),
        };
      }
      await recordApplied(step.applied);
      appliedCount += 1;
    }

    if (shouldRetain) await retainActiveRoots();
    lastSyncedEpoch = startEpoch;
    return {
      status: "synced",
      tip: currentTip()!,
      appliedCount,
      rolledBackCount,
    };
  };

  return Object.freeze({
    sync: () => {
      const run = syncTail.then(syncOnce, syncOnce);
      syncTail = run.catch(() => undefined);
      return run;
    },
    tip: currentTip,
    chain: () => applied.map((b) => ({ ...b })),
  });
};
