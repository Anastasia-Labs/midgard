import {
  EMPTY_LEDGER_ROOT,
  LedgerNotRetained,
  type LedgerStore,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import * as SDK from "@al-ft/midgard-sdk/core";

import { createWatcherLedgerSnapshotBootstrap } from "./da/index.js";
import {
  type EagerLandedTipDriver,
  type EagerLandedTipHandlers,
  type EagerLandedTipSyncResult,
  hashBlockHeader,
  hasRetainedRoot,
  HEAD_RANK,
  replayCanonicalBlock,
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

  const retainActiveRoots = async (extraRoot?: string): Promise<void> => {
    const roots = new Set<string>();
    for (const entry of applied) roots.add(entry.utxosRoot);
    if (extraRoot !== undefined) roots.add(extraRoot);
    await input.store.retain(roots);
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
    applied = applied.slice(0, keepIndex + 1);
    const to = applied[applied.length - 1]!;
    await handlers.onRollback?.({
      toHeaderHash: to.headerHash,
      toUtxosRoot: to.utxosRoot,
      rolledBackHeaders: rolledBack,
      reason: startEpoch !== lastSyncedEpoch ? "reorg" : "header_removed",
    });
    return rolledBack.length;
  };

  const adoptConfirmedAnchor = async (
    confirmed: ReplicaConfirmedAnchor,
    confirmedLevel: "merged" | "final",
    existingLedger?: Awaited<ReturnType<LedgerStore["at"]>>,
  ): Promise<void> => {
    const ledger =
      existingLedger ?? (await input.store.at(confirmed.utxosRoot));
    applied = [
      {
        headerHash: confirmed.headerHash,
        prevHeaderHash: SDK.GENESIS_HEADER_HASH,
        utxosRoot: confirmed.utxosRoot,
        headLevel: confirmedLevel,
      },
    ];
    await handlers.onSnapshotBootstrapped?.({
      headerHash: confirmed.headerHash,
      utxosRoot: confirmed.utxosRoot,
      headLevel: confirmedLevel,
      ledger,
    });
  };

  /**
   * Walks merged blocks from `confirmed.headerHash` back to a tracked ancestor
   * in `applied` (preferred), a retained root in `store`, or genesis, then
   * replays forward to `confirmed`.
   */
  const deriveConfirmedByReplay = async (
    confirmed: ReplicaConfirmedAnchor,
    startEpoch: number,
  ): Promise<
    | { readonly kind: "ok"; readonly rolledBackCount: number }
    | { readonly kind: "rewound" }
    | { readonly kind: "unavailable" }
  > => {
    const appliedIndexByHash = new Map(
      applied.map((entry, idx) => [entry.headerHash, idx]),
    );
    const chain: { headerHash: string; header: SDK.Header }[] = [];
    let cursorHash = confirmed.headerHash;
    let ancestorIdx: number | undefined;

    while (cursorHash !== SDK.GENESIS_HEADER_HASH) {
      const existingIdx = appliedIndexByHash.get(cursorHash);
      if (existingIdx !== undefined) {
        ancestorIdx = existingIdx;
        break;
      }
      const header = await input.source.headerAt(cursorHash);
      if (header === undefined) return { kind: "unavailable" };
      if ((await hashBlockHeader(header)) !== cursorHash) {
        throw new Error(`header served for ${cursorHash} hash mismatch`);
      }
      chain.push({ headerHash: cursorHash, header });
      const prevIdx = appliedIndexByHash.get(header.prevHeaderHash);
      if (
        prevIdx !== undefined &&
        applied[prevIdx]!.utxosRoot === header.prevUtxosRoot
      ) {
        ancestorIdx = prevIdx;
        break;
      }
      if (
        applied.length === 0 &&
        (await hasRetainedRoot(input.store, header.prevUtxosRoot))
      ) {
        break;
      }
      cursorHash = header.prevHeaderHash;
    }

    let rolledBackCount = 0;
    if (applied.length > 0) {
      if (ancestorIdx === undefined) return { kind: "unavailable" };
      rolledBackCount = await rollbackTo(ancestorIdx, startEpoch);
    }

    const confirmedLevel: "merged" | "final" = confirmed.isFinal
      ? "final"
      : "merged";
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
      applied.push({
        headerHash,
        prevHeaderHash: header.prevHeaderHash,
        utxosRoot: header.utxosRoot,
        headLevel: confirmedLevel,
      });
      await handlers.onBlockApplied?.({
        ...step.applied,
        headLevel: confirmedLevel,
      });
    }
    return { kind: "ok", rolledBackCount };
  };

  const initializeAtConfirmed = async (
    canonical: ReplicaCanonicalChainState,
    startEpoch: number,
  ): Promise<"ready" | "pending" | "rewound"> => {
    const { confirmed } = canonical;
    const confirmedLevel: "merged" | "final" = confirmed.isFinal
      ? "final"
      : "merged";
    if (confirmed.headerHash === SDK.GENESIS_HEADER_HASH) {
      applied = [
        {
          headerHash: SDK.GENESIS_HEADER_HASH,
          prevHeaderHash: SDK.GENESIS_HEADER_HASH,
          utxosRoot: EMPTY_LEDGER_ROOT,
          headLevel: "final",
        },
      ];
      return "ready";
    }
    try {
      const existingLedger = await input.store.at(confirmed.utxosRoot);
      await adoptConfirmedAnchor(confirmed, confirmedLevel, existingLedger);
      return "ready";
    } catch (error) {
      if (!(error instanceof LedgerNotRetained)) throw error;
    }
    const replayed = await deriveConfirmedByReplay(confirmed, startEpoch);
    if (replayed.kind === "rewound") return "rewound";
    if (replayed.kind === "ok") return "ready";

    const peers = input.source.snapshotPeers?.() ?? [];
    if (peers.length > 0) {
      const bootstrapped = await snapshotBootstrap(peers, confirmed.utxosRoot);
      if (input.source.epoch() !== startEpoch) return "rewound";
      if (bootstrapped) {
        await adoptConfirmedAnchor(confirmed, confirmedLevel);
        return "ready";
      }
    }
    return "pending";
  };

  const promoteAndTrim = async (
    confirmedIdx: number,
    canonical: ReplicaCanonicalChainState,
  ): Promise<boolean> => {
    const confirmedLevel: "merged" | "final" = canonical.confirmed.isFinal
      ? "final"
      : "merged";
    const levelChanges: ReplicaHeadLevelChange[] = [];
    for (let i = 0; i <= confirmedIdx; i += 1) {
      const entry = applied[i]!;
      if (HEAD_RANK[confirmedLevel] > HEAD_RANK[entry.headLevel]) {
        entry.headLevel = confirmedLevel;
        levelChanges.push({
          headerHash: entry.headerHash,
          headLevel: confirmedLevel,
        });
      }
    }
    for (
      let offset = 0;
      confirmedIdx + 1 + offset < applied.length;
      offset += 1
    ) {
      const entry = applied[confirmedIdx + 1 + offset]!;
      const targetLevel = canonical.queue[offset]!.headLevel;
      if (HEAD_RANK[targetLevel] > HEAD_RANK[entry.headLevel]) {
        entry.headLevel = targetLevel;
        levelChanges.push({
          headerHash: entry.headerHash,
          headLevel: targetLevel,
        });
      }
    }
    if (levelChanges.length > 0) {
      await handlers.onHeadLevelsChanged?.(levelChanges);
    }
    // Trim finalized history strictly below the latest final anchor so memory
    // and LedgerStore stay bounded.
    if (canonical.confirmed.isFinal && confirmedIdx > 0) {
      applied = applied.slice(confirmedIdx);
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
      const trimmed = await promoteAndTrim(confirmedIdx, canonical);
      return {
        kind: "ok",
        rolledBackCount,
        pruned: trimmed || rolledBackCount > 0,
      };
    }

    // Confirmed root moved outside our tracked chain: try deriving forward from
    // an existing tracked ancestor first (normal merge catch-up or shallow reorg).
    const derived = await deriveConfirmedByReplay(
      canonical.confirmed,
      startEpoch,
    );
    if (derived.kind === "rewound") return { kind: "rewound" };
    if (derived.kind === "ok") {
      const newConfirmedIdx = applied.length - 1;
      const trimmed = await promoteAndTrim(newConfirmedIdx, canonical);
      return {
        kind: "ok",
        rolledBackCount: derived.rolledBackCount,
        pruned: trimmed || derived.rolledBackCount > 0,
      };
    }

    // Completely disjoint or past DA retention: reset and re-bootstrap at confirmed.
    applied = [];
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
        if (shouldRetain)
          await retainActiveRoots(canonical.confirmed.utxosRoot);
        lastSyncedEpoch = startEpoch;
        return {
          status: "pending",
          waitingForHeaderHash: block.headerHash,
          tip: currentTip(),
        };
      }
      if (step.kind === "refused") {
        await handlers.onBlockRefused?.(step.refusal);
        if (shouldRetain)
          await retainActiveRoots(canonical.confirmed.utxosRoot);
        lastSyncedEpoch = startEpoch;
        return {
          status: "refused",
          refusal: step.refusal,
          tip: currentTip(),
        };
      }
      applied.push({
        headerHash: block.headerHash,
        prevHeaderHash: block.prevHeaderHash,
        utxosRoot: block.header.utxosRoot,
        headLevel: block.headLevel,
      });
      appliedCount += 1;
      await handlers.onBlockApplied?.(step.applied);
    }

    if (shouldRetain) await retainActiveRoots(canonical.confirmed.utxosRoot);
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
