/**
 * Configuration of the commit-time MPF pipeline.
 */

import { type L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import type { SoftFeedRejection } from "@al-ft/midgard-core/soft-feed";
import type { DaTransactionCut } from "@al-ft/midgard-da/blob-client";
import type { Ledger } from "@al-ft/midgard-fault-proofs/ledger-store";
import { Effect } from "effect";

import type { EntryWithTimeStamp } from "../database/utils/tx.js";
import type { Database } from "../services/database.js";
import type { CommitTxDeltas } from "./commit-tx-deltas.js";
import type {
  RetainedEventToStepMember,
  RetainedTransitionTraceMember,
} from "./trace-events.js";
import { type NativeMpfBuildContext } from "./transition-trace.js";

/** Stream only ordered, selected transactions and assembled trace members. */
export type CommitStream = {
  readonly transactionCuts?: () => Promise<readonly DaTransactionCut[]>;
  readonly selected: (
    transactions: readonly EntryWithTimeStamp[],
    final: boolean,
  ) => void;
  readonly trace: (
    steps: readonly RetainedTransitionTraceMember[],
    events: readonly RetainedEventToStepMember[],
    final: boolean,
  ) => void;
};

export const COMMIT_STREAM_BATCH = 512;

export type ProcessMpfsConfig = {
  readonly stream?: CommitStream;
  /** Start reading a possible continuation once the accepted prefix is final. */
  readonly onMempoolPrefix?: (
    rows: readonly EntryWithTimeStamp[],
  ) => Effect.Effect<void, never, Database>;
  readonly normalDaBudget?: number;
  readonly maxLedgerOps?: number;
  readonly maxTransitionSteps?: number;
  readonly forcedValidation?: {
    readonly expectedNetworkId: bigint;
    readonly minFeeA: bigint;
    readonly minFeeB: bigint;
    readonly bucketConcurrency: number;
    readonly slotForUnixTime: (unixTimeMs: number) => bigint;
    /** The slot mapping script contexts carry their validity range in. */
    readonly l1SlotConfig: L1SlotConfig;
  };
  readonly currentBlockStartTime?: Date;
  /** Fixed source-owned coverage end; event selection never moves beyond it. */
  readonly fixedBlockEndTime?: Date;
  /** Fixed commit clock used by validity verdicts and the authenticated block slot. */
  readonly fixedBlockTime?: Date;
  readonly depositOnlyEndTime?: Date;
  readonly depositVisibilityBarrierTime?: Date;
  readonly txOrderVisibilityBarrierTime?: Date;
  readonly withdrawalVisibilityBarrierTime?: Date;
  readonly recordCorpusPath?: string;
  /** Runs once a commit-stage rejection's mempool_ledger revert commits,
   * with the hex outrefs of the rows it deleted or inserted and the
   * transactions it rejected. */
  readonly onMempoolLedgerReverted?: (
    outRefs: readonly string[],
    rejected: readonly SoftFeedRejection[],
  ) => Effect.Effect<void>;
  /** Runs when a commit stage holds the build, and once per commit stage
   * whose rejections reach the build's limit. */
  readonly onCommitBuildAlarm?: (
    alarm: "held" | "breaker",
    stage: string,
  ) => Effect.Effect<void>;
  /**
   * Normal transactions a later commit stage could not take, keyed by
   * transaction id hex: they are rejected with the given code before
   * validation, so the block is built without them.
   */
  readonly commitEvictions?: ReadonlyMap<
    string,
    { readonly code: string; readonly detail: string }
  >;
  /** What the mempool stored with the candidate transactions
   * (`readCommitTxDeltas`). */
  readonly txDeltas: CommitTxDeltas;
  /** The block's base ledger: the ledger at the native generation's base
   * root, which every phase reads by key. */
  readonly baseLedger: Ledger;
  /** The native owner generation every commit builds its ledger root on. */
  readonly nativeMpf: NativeMpfBuildContext;
};
