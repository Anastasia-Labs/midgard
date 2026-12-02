import { type L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import { isDaError } from "@al-ft/midgard-da";
import {
  type BlockReplayLedgerChange,
  isReplayLocalFault,
  replayBlockEvents,
  ReplayLocalFault,
} from "@al-ft/midgard-fault-proofs/block-replay";
import {
  EMPTY_LEDGER_ROOT,
  type Ledger,
  LedgerNotRetained,
  type LedgerStore,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import type {
  BlockReplayMaterial,
  ReplayedLedgerRefusal,
  ReplayedLedgerSource,
} from "@al-ft/midgard-fault-proofs/replayed-ledger";
import { isRetainedDaPayloadUnavailableError } from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import { isFraudProofL1WaitError } from "@al-ft/midgard-fault-proofs/workflow/l1-source";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import { Cause, Effect, Exit } from "effect";

import type { WatcherLedgerSnapshotPeer } from "./da/index.js";
import { isWatcherL1TransientFailure } from "./l1/transient-failure.js";

/** Explicit L1+DA head finality levels (`U1` in l1-architecture-plan.md). */
export type ReplicaHeadLevel = "landed" | "safe" | "merged" | "final";

/** Plutus verification policy for eager block replay (`--verify-scripts`). */
export type ReplicaScriptVerificationMode = "full" | "optimistic";

export type ReplicaConfirmedAnchor = Readonly<{
  headerHash: string;
  utxosRoot: string;
  endTimeMs: bigint;
  /** True when confirmed root is deep enough (>= automaticRecoveryMaxDepth) to be final. */
  isFinal: boolean;
}>;

export type ReplicaQueuedBlock = Readonly<{
  headerHash: string;
  prevHeaderHash: string;
  header: SDK.Header;
  blockTimeMs: number;
  anchorSlot: number;
  anchorHeight: number;
  headLevel: "landed" | "safe";
}>;

export type ReplicaCanonicalChainState = Readonly<{
  tipHeight: number;
  tipSlot: number;
  confirmed: ReplicaConfirmedAnchor;
  /** Canonical state-queue headers in linked-list order from confirmed root to tail. */
  queue: readonly ReplicaQueuedBlock[];
}>;

/** Keyless L1 + DA source consumed by `createEagerLandedTipDriver`. */
export type ReplicaChainSource = Readonly<{
  /** Monotonic L1 rewind generation counter for atomic fencing. */
  epoch(): number;
  /** Reads the canonical confirmed root and queued headers at L1 tip, or `undefined` before init. */
  readCanonicalState(): Promise<ReplicaCanonicalChainState | undefined>;
  /** Historical header lookup for walking merged blocks below current queue. */
  headerAt(headerHash: string): Promise<SDK.Header | undefined>;
  /** Retained DA payload lookup for `headerHash`; `undefined` when unavailable. */
  payloadAt(headerHash: string): Promise<SDKDa.DaPayload | undefined>;
  /** Consumes the exact wire-format DA payload envelope bytes for the last `payloadAt(headerHash)` fetch. */
  takePayloadEnvelope?(headerHash: string): Buffer | undefined;
  /** Authenticated L1 material for replaying `payload`. */
  materialFor(payload: SDKDa.DaPayload): Promise<BlockReplayMaterial>;
  l1SlotConfig: L1SlotConfig;
  /** Optional unbound-payload tracking for Unattested state-queue headers. */
  binding?: ReplayedLedgerSource["binding"];
  /** Optional snapshot peers used when cold-starting past DA retention. */
  snapshotPeers?: () => readonly WatcherLedgerSnapshotPeer[];
}>;

export type ReplicaAppliedBlock = Readonly<{
  headerHash: string;
  prevHeaderHash: string;
  header: SDK.Header;
  blockTimeMs: number;
  anchorSlot: number;
  anchorHeight: number;
  headLevel: ReplicaHeadLevel;
  /** Net pre-state out-refs deleted by this block (intra-block create+spend cancelled). */
  spent: readonly string[];
  /** Net post-state outputs created by this block, keyed by out-ref CBOR hex. */
  produced: ReadonlyMap<string, Buffer>;
  /** Accepted L2 transaction ids (hex) in canonical order. */
  txIds: readonly string[];
  /** Accepted L2 transactions as `[txIdHex, txCborHex]` pairs in canonical order. */
  transactions: readonly (readonly [string, string])[];
  /** Retained DA payload replayed for this block. */
  payload: SDKDa.DaPayload;
  /** Exact wire-format DA payload envelope bytes committed on-chain, when fetched over DA transport. */
  payloadEnvelopeCbor?: Buffer;
  /** Deposit event ids included in this block. */
  depositIds: readonly string[];
  /** Withdrawal event ids included in this block. */
  withdrawalIds: readonly string[];
  /** Forced transaction order ids included in this block. */
  forcedTxIds: readonly string[];
  /** Persisted post-block MPF `Ledger`. */
  ledger: Ledger;
}>;

export type ReplicaRollbackEvent = Readonly<{
  toHeaderHash: string;
  toUtxosRoot: string;
  /** Rolled-back headers in reverse order (newest first, ready for undo replay). */
  rolledBackHeaders: readonly string[];
  reason: "reorg" | "header_removed";
}>;

export type ReplicaHeadLevelChange = Readonly<{
  headerHash: string;
  headLevel: ReplicaHeadLevel;
}>;

export type ReplicaSnapshotBootstrapEvent = Readonly<{
  headerHash: string;
  utxosRoot: string;
  headLevel: "merged" | "final";
  ledger: Ledger;
}>;

export type ReplicaTrackedTip = Readonly<{
  headerHash: string;
  prevHeaderHash: string;
  utxosRoot: string;
  headLevel: ReplicaHeadLevel;
}>;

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
  /** Tracked chain from latest final/anchor block through current tip (ordered oldest to newest). */
  chain(): readonly ReplicaTrackedTip[];
}>;

export const HEAD_RANK: Readonly<Record<ReplicaHeadLevel, number>> = {
  landed: 0,
  safe: 1,
  merged: 2,
  final: 3,
};

export type ReplayOneBlockOutcome =
  | { readonly kind: "applied"; readonly applied: ReplicaAppliedBlock }
  | { readonly kind: "pending" }
  | { readonly kind: "rewound" }
  | { readonly kind: "refused"; readonly refusal: ReplayedLedgerRefusal };

const isSourcePending = (error: unknown): boolean =>
  isWatcherL1TransientFailure(error) ||
  isFraudProofL1WaitError(error) ||
  isRetainedDaPayloadUnavailableError(error) ||
  (isDaError(error) && error.retryable);

const isScriptEvaluationIndeterminate = (error: unknown): error is Error =>
  error instanceof Error &&
  (error as { readonly _tag?: unknown })._tag ===
    "ScriptEvaluationIndeterminate";

export const hashBlockHeader = (header: SDK.Header): Promise<string> =>
  Effect.runPromise(SDK.hashBlockHeader(header));

export const reduceBlockDelta = (
  mutations: readonly BlockReplayLedgerChange[],
): Readonly<{
  spent: readonly string[];
  produced: ReadonlyMap<string, Buffer>;
}> => {
  const spent = new Set<string>();
  const produced = new Map<string, Buffer>();
  for (const { key, output } of mutations) {
    if (output === null) {
      if (produced.has(key)) {
        produced.delete(key);
      } else {
        spent.add(key);
      }
    } else {
      spent.delete(key);
      produced.set(key, output);
    }
  }
  return { spent: [...spent], produced };
};

export const hasRetainedRoot = async (
  store: LedgerStore,
  root: string,
): Promise<boolean> => {
  if (root === EMPTY_LEDGER_ROOT) return true;
  try {
    await store.at(root);
    return true;
  } catch (error) {
    if (error instanceof LedgerNotRetained) return false;
    throw error;
  }
};

const noopOptimisticVerdicts = Object.freeze({
  onScriptRun: () => undefined,
  onTransaction: () => undefined,
});

export const replayCanonicalBlock = async (
  input: Readonly<{
    store: LedgerStore;
    source: ReplicaChainSource;
    verifyScripts: ReplicaScriptVerificationMode;
    block: ReplicaQueuedBlock;
    parentRoot: string;
    startEpoch: number;
  }>,
): Promise<ReplayOneBlockOutcome> => {
  const { store, source, verifyScripts, block, parentRoot, startEpoch } = input;
  if (source.epoch() !== startEpoch) return { kind: "rewound" };
  if (block.header.prevUtxosRoot !== parentRoot) {
    return {
      kind: "refused",
      refusal: {
        headerHash: block.headerHash,
        kind: "parent-mismatch",
        detail: `block ${block.headerHash} expects prev_utxos_root ${block.header.prevUtxosRoot}, parent opens ${parentRoot}`,
      },
    };
  }
  let payload: SDKDa.DaPayload | undefined;
  try {
    payload = await source.payloadAt(block.headerHash);
  } catch (error) {
    if (isSourcePending(error)) return { kind: "pending" };
    throw error;
  }
  if (payload === undefined) return { kind: "pending" };
  const payloadHash = await hashBlockHeader(payload.block_body.header);
  if (
    payloadHash !== block.headerHash ||
    payload.block_body.header_hash !== block.headerHash
  ) {
    throw new Error(
      `retained payload served for ${block.headerHash} hashes to ${payloadHash}`,
    );
  }
  let material: BlockReplayMaterial;
  try {
    material = await source.materialFor(payload);
  } catch (error) {
    if (isSourcePending(error)) return { kind: "pending" };
    throw error;
  }
  const parentLedger = await store.at(parentRoot);
  let blockMutations: readonly BlockReplayLedgerChange[] = [];
  const exit = await Effect.runPromiseExit(
    replayBlockEvents({
      header: block.header,
      parent: parentLedger,
      expectedNetworkId: block.header.expectedNetworkId,
      minFeeA: block.header.minFeeA,
      minFeeB: block.header.minFeeB,
      blockSlot: block.header.blockSlot,
      l1SlotConfig: source.l1SlotConfig,
      payload,
      ...material,
      ...(verifyScripts === "optimistic"
        ? { committedVerdicts: noopOptimisticVerdicts }
        : {}),
      onBlockMutations: (mutations) => {
        blockMutations = mutations;
      },
    }),
  );
  if (source.epoch() !== startEpoch) return { kind: "rewound" };
  if (!Exit.isSuccess(exit)) {
    const causes = [
      ...Cause.defects(exit.cause),
      ...Cause.failures(exit.cause),
    ];
    const local = causes.find(isReplayLocalFault);
    if (local !== undefined) throw local;
    const noVerdict = causes.find(isScriptEvaluationIndeterminate);
    if (noVerdict !== undefined) {
      throw new ReplayLocalFault({
        message: `replay of ${block.headerHash} has no script verdict: ${noVerdict.message}`,
        cause: noVerdict,
      });
    }
    if (source.binding?.unbound(block.headerHash) === true) {
      source.binding.release(block.headerHash);
      return { kind: "pending" };
    }
    return {
      kind: "refused",
      refusal: {
        headerHash: block.headerHash,
        kind: "replay-refused",
        detail: String(exit.cause),
      },
    };
  }
  const postLedger = exit.value;
  if (postLedger.root !== block.header.utxosRoot) {
    const detail = `replayed ledger after ${block.headerHash} opens ${postLedger.root}, header commits ${block.header.utxosRoot}`;
    if (source.binding?.unbound(block.headerHash) === true) {
      source.binding.release(block.headerHash);
      return { kind: "pending" };
    }
    return {
      kind: "refused",
      refusal: {
        headerHash: block.headerHash,
        kind: "root-mismatch",
        detail,
      },
    };
  }
  if (source.epoch() !== startEpoch) return { kind: "rewound" };
  await store.persist(postLedger);
  const { spent, produced } = reduceBlockDelta(blockMutations);
  const payloadEnvelopeCbor = source.takePayloadEnvelope?.(block.headerHash);
  const body = payload.block_body;
  return {
    kind: "applied",
    applied: Object.freeze({
      headerHash: block.headerHash,
      prevHeaderHash: block.prevHeaderHash,
      header: block.header,
      blockTimeMs: block.blockTimeMs,
      anchorSlot: block.anchorSlot,
      anchorHeight: block.anchorHeight,
      headLevel: block.headLevel,
      spent,
      produced,
      txIds: body.transactions.map(([txId]) => txId),
      transactions: body.transaction_preimages,
      payload,
      ...(payloadEnvelopeCbor === undefined ? {} : { payloadEnvelopeCbor }),
      depositIds: body.deposits.map(([id]) => id),
      withdrawalIds: body.withdrawals.map(([id]) => id),
      forcedTxIds: body.forced_transactions.map(([id]) => id),
      ledger: postLedger,
    }),
  };
};
