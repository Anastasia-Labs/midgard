import {
  EMPTY_LEDGER_ROOT,
  type LedgerStore,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import type { ReplayedLedgerRefusal } from "@al-ft/midgard-fault-proofs/replayed-ledger";
import * as SDK from "@al-ft/midgard-sdk/core";

import { createWatcherLedgerSnapshotBootstrap } from "./da/index.js";
import {
  hashBlockHeader,
  hasRetainedRoot,
  replayCanonicalBlock,
  type ReplicaAppliedBlock,
  type ReplicaCanonicalChainState,
  type ReplicaChainSource,
  type ReplicaConfirmedAnchor,
  type ReplicaHeadLevel,
  type ReplicaHeadLevelChange,
  type ReplicaRollbackEvent,
  type ReplicaScriptVerificationMode,
  type ReplicaSnapshotBootstrapEvent,
  type ReplicaTrackedTip,
} from "./landed-tip-replay.js";

export type {
  ReplicaAppliedBlock,
  ReplicaCanonicalChainState,
  ReplicaChainSource,
  ReplicaConfirmedAnchor,
  ReplicaHeadLevel,
  ReplicaHeadLevelChange,
  ReplicaQueuedBlock,
  ReplicaRollbackEvent,
  ReplicaScriptVerificationMode,
  ReplicaSnapshotBootstrapEvent,
  ReplicaTrackedTip,
} from "./landed-tip-replay.js";

export type EagerLandedTipHandlers = Readonly<{
  onSnapshotBootstrapped?: (
    event: ReplicaSnapshotBootstrapEvent,
  ) => void | Promise<void>;
  onBlockApplied?: (block: ReplicaAppliedBlock) => void | Promise<void>;
  onRollback?: (event: ReplicaRollbackEvent) => void | Promise<void>;
  onHeadLevelsChanged?: (
    changes: readonly ReplicaHeadLevelChange[],
  ) => void | Promise<void>;
  onBlockRefused?: (refusal: ReplayedLedgerRefusal) => void | Promise<void>;
}>;

export type EagerLandedTipSyncResult =
  | Readonly<{ status: "unready" }>
  | Readonly<{ status: "rewound" }>
  | Readonly<{
      status: "pending";
      waitingForHeaderHash: string;
      tip?: ReplicaTrackedTip;
    }>
  | Readonly<{
      status: "refused";
      refusal: ReplayedLedgerRefusal;
      tip?: ReplicaTrackedTip;
    }>
  | Readonly<{
      status: "synced";
      tip: ReplicaTrackedTip;
      appliedCount: number;
      rolledBackCount: number;
    }>;

export type EagerLandedTipDriver = Readonly<{
  /** Reconciles against the latest canonical L1 state queue and eagerly replays all available blocks. */
  sync(): Promise<EagerLandedTipSyncResult>;
  /** Current tracked landed tip, or `undefined` before initial sync completes. */
  tip(): ReplicaTrackedTip | undefined;
  /** Tracked chain from anchor through current tip (ordered oldest to newest). */
  chain(): readonly ReplicaTrackedTip[];
}>;

type MutableTrackedBlock = {
  readonly headerHash: string;
  readonly prevHeaderHash: string;
  readonly utxosRoot: string;
  headLevel: ReplicaHeadLevel;
};

const HEAD_RANK: Readonly<Record<ReplicaHeadLevel, number>> = {
  landed: 0,
  safe: 1,
  merged: 2,
  final: 3,
};

/**
 * Eager landed-tip replay driver shared by `mg-node` and verification tooling.
 * Advances on every L1 state-queue append, tracks explicit `landed -> safe ->
 * merged -> final` head levels, supports both full parallel Rust UPLC and
 * optimistic script verification, emits net per-block UTxO deltas and atomic
 * rollback notifications, and supports snapshot bootstrap when historical DA
 * payloads have expired.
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

  /** Walks merged blocks from `confirmed.headerHash` back to a retained root (or genesis) and replays forward. */
  const deriveConfirmedByReplay = async (
    confirmed: ReplicaConfirmedAnchor,
    startEpoch: number,
  ): Promise<"ok" | "rewound" | "unavailable"> => {
    const chain: { headerHash: string; header: SDK.Header }[] = [];
    let cursorHash = confirmed.headerHash;
    while (cursorHash !== SDK.GENESIS_HEADER_HASH) {
      const header = await input.source.headerAt(cursorHash);
      if (header === undefined) return "unavailable";
      if ((await hashBlockHeader(header)) !== cursorHash) {
        throw new Error(`header served for ${cursorHash} hash mismatch`);
      }
      chain.push({ headerHash: cursorHash, header });
      if (await hasRetainedRoot(input.store, header.prevUtxosRoot)) break;
      cursorHash = header.prevHeaderHash;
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
      if (step.kind === "rewound") return "rewound";
      if (step.kind === "pending") return "unavailable";
      if (step.kind === "refused") {
        await handlers.onBlockRefused?.(step.refusal);
        return "unavailable";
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
    return "ok";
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
    if (await hasRetainedRoot(input.store, confirmed.utxosRoot)) {
      const ledger = await input.store.at(confirmed.utxosRoot);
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
      return "ready";
    }
    const replayed = await deriveConfirmedByReplay(confirmed, startEpoch);
    if (replayed === "rewound") return "rewound";
    if (replayed === "ok") return "ready";

    const peers = input.source.snapshotPeers?.() ?? [];
    if (peers.length > 0) {
      const bootstrapped = await snapshotBootstrap(peers, confirmed.utxosRoot);
      if (input.source.epoch() !== startEpoch) return "rewound";
      if (bootstrapped) {
        const ledger = await input.store.at(confirmed.utxosRoot);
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
        return "ready";
      }
    }
    return "pending";
  };

  const reconcileTracked = async (
    canonical: ReplicaCanonicalChainState,
    startEpoch: number,
  ): Promise<
    | { readonly kind: "ok"; readonly rolledBackCount: number }
    | { readonly kind: "rewound" }
    | { readonly kind: "pending" }
  > => {
    const confirmedLevel: "merged" | "final" = canonical.confirmed.isFinal
      ? "final"
      : "merged";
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
      let rolledBackCount = 0;
      if (keepIndex < applied.length - 1) {
        const rolledBack = applied
          .slice(keepIndex + 1)
          .reverse()
          .map((b) => b.headerHash);
        rolledBackCount = rolledBack.length;
        applied = applied.slice(0, keepIndex + 1);
        const to = applied[applied.length - 1]!;
        await handlers.onRollback?.({
          toHeaderHash: to.headerHash,
          toUtxosRoot: to.utxosRoot,
          rolledBackHeaders: rolledBack,
          reason: startEpoch !== lastSyncedEpoch ? "reorg" : "header_removed",
        });
      }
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
      return { kind: "ok", rolledBackCount };
    }

    const queueByHash = new Map(canonical.queue.map((q) => [q.headerHash, q]));
    let keepIndex = -1;
    for (let i = applied.length - 1; i >= 0; i -= 1) {
      const entry = applied[i]!;
      if (
        entry.headerHash === SDK.GENESIS_HEADER_HASH &&
        canonical.confirmed.headerHash === SDK.GENESIS_HEADER_HASH
      ) {
        keepIndex = i;
        break;
      }
      const q = queueByHash.get(entry.headerHash);
      if (q !== undefined && q.header.utxosRoot === entry.utxosRoot) {
        keepIndex = i;
        break;
      }
    }
    if (keepIndex >= 0 && keepIndex < applied.length - 1) {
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
      return { kind: "ok", rolledBackCount: rolledBack.length };
    }
    if (keepIndex >= 0) return { kind: "ok", rolledBackCount: 0 };

    const oldHeaders = applied
      .slice(1)
      .reverse()
      .map((b) => b.headerHash);
    applied = [];
    const init = await initializeAtConfirmed(canonical, startEpoch);
    if (init === "rewound") return { kind: "rewound" };
    if (init === "pending") return { kind: "pending" };
    return { kind: "ok", rolledBackCount: oldHeaders.length };
  };

  const syncOnce = async (): Promise<EagerLandedTipSyncResult> => {
    const startEpoch = input.source.epoch();
    const canonical = await input.source.readCanonicalState();
    if (canonical === undefined) return { status: "unready" };
    if (input.source.epoch() !== startEpoch) return { status: "rewound" };

    let rolledBackCount = 0;
    if (applied.length === 0) {
      const init = await initializeAtConfirmed(canonical, startEpoch);
      if (init === "rewound") return { status: "rewound" };
      if (init === "pending") {
        return {
          status: "pending",
          waitingForHeaderHash: canonical.confirmed.headerHash,
        };
      }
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
        lastSyncedEpoch = startEpoch;
        return {
          status: "pending",
          waitingForHeaderHash: block.headerHash,
          tip: currentTip(),
        };
      }
      if (step.kind === "refused") {
        await handlers.onBlockRefused?.(step.refusal);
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
