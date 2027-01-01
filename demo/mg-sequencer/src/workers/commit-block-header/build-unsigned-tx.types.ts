import type * as SDK from "@al-ft/midgard-sdk/core";
import type { Effect } from "effect";

import {
  type NoInlineSubmitDefer,
  type TxSignError,
  TxSubmitError,
} from "../../transactions/utils.await-required-output-visibility.js";
import type { CommitTimingDueWork } from "../utils/scheduler-refresh.scheduler-refresh-due-work-from-no-inline-submit-defer.js";

/** Whether a no-inline defer left anything to resubmit. */
export const commitSubmitDeferMessage = (defer: NoInlineSubmitDefer) =>
  `Commit block submit deferred in no-inline mode (${defer.kind}, current slot ${defer.currentSlot.toString()}, target slot ${defer.targetSlot.toString()}, due slot ${defer.dueSlot.toString()}): ${
    defer.kind === "pre_submit_validity"
      ? "before its signed intent was persisted; nothing was sent"
      : "the provider refused its persisted signed intent as not yet valid; the signed intent is retained for rebroadcast of its exact bytes"
  }`;

/** The commit's deferred submit as an error that carries the due slot. */
export const commitSubmitDeferError = (
  defer: NoInlineSubmitDefer,
  headerHash: string,
) =>
  new TxSubmitError({
    message: commitSubmitDeferMessage(defer),
    txHash: headerHash,
    dueSlot: defer.dueSlot,
    cause: defer,
  });

export type CommitBlock<E, R> = {
  readonly utxosRoot: string;
  readonly txsRoot: string;
  readonly depositsRoot: string;
  readonly withdrawalsRoot: string;
  readonly transitionCommitments: SDK.HeaderTransitionCommitments;
  readonly prepareDaCommitProof: PrepareDaCommitProofFn<E, R>;
  readonly totalFees: bigint;
};

export type BuiltCommitTx = {
  readonly preparedTxHash: string;
  readonly blocks: readonly {
    readonly headerHash: string;
    readonly headerCbor: Buffer;
    readonly nodeDatumCbor: string;
    readonly outputIndex: number;
  }[];
  /** The header's covered window end. */
  readonly blockEndTimeMs: number;
  /** The node's `block_time`: the commit's inclusive validity upper bound. */
  readonly blockTimeMs: number;
  readonly txValidFromMs: number;
  readonly txValidToMs: number;
  readonly signAndSubmitProgram: Effect.Effect<
    string,
    TxSignError | TxSubmitError
  >;
  readonly txSize: number;
  /** Set when the ledger's transaction limits left `blocks` shorter than
   * the blocks offered: the most a commit transaction fits. */
  readonly commitBlockFit?: number;
};

export type CommitBuildResult = BuiltCommitTx | CommitTimingDueWork;

export type PrepareDaCommitProofFn<E = never, R = never> = (input: {
  readonly headerHash: string;
  readonly header: SDK.Header;
  readonly blockEndTimeMs: number;
  readonly blockTimeMs: number;
}) => Effect.Effect<
  {
    readonly daCommitProof: SDK.DaCommitProof;
  },
  E,
  R
>;
