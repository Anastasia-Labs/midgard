import type { DaBlobClient } from "@al-ft/midgard-da/blob-client";
import type * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";

import type { CommitAnchor } from "../../database/commit-anchor.js";
import type {
  DepositsDB,
  ForcedTransactionsDB,
  TxUtils as TxTable,
  WithdrawalsDB,
} from "../../database/index.js";
import type {
  LedgerDelta,
  NativeMpfReplayBuild,
  RetainedEventToStepMember,
  RetainedTransitionTraceMember,
} from "../../mpf/index.js";
import type { ContractDeploymentIdentityValue } from "../../services/midgard-contracts.load-reference-script-auth-validator.js";
import type {
  NativeMpfPromotion,
  WorkerInput,
} from "../utils/commit-block-header.js";
import type { CommitDaEntries } from "../utils/commit-da-entries.js";
import type { CommitSubmissionHooks } from "./submission-hooks.js";

/** The user-event-only submission boundary, including separate coverage and commit clocks. */
export type SubmitDepositOnlyCommitInput = CommitSubmissionHooks & {
  readonly seal?: DaBlobClient["seal"];
  readonly measuredDa?: {
    readonly entries: CommitDaEntries;
    readonly bytes: number;
  };
  readonly contracts: SDK.MidgardValidators;
  readonly deploymentIdentity?: ContractDeploymentIdentityValue;
  readonly hubOraclePolicyId: string;
  readonly latestBlock: SDKStateQueue.StateQueueUTxO;
  readonly endTime: Date;
  readonly blockTimeMs?: number;
  readonly includedDepositEntries: readonly DepositsDB.Entry[];
  readonly includedDepositEventIds: readonly Buffer[];
  readonly includedForcedTransactionEntries: readonly ForcedTransactionsDB.Entry[];
  readonly includedForcedTransactionEventIds: readonly Buffer[];
  readonly includedWithdrawalEntries: readonly WithdrawalsDB.Entry[];
  readonly includedWithdrawalEventIds: readonly Buffer[];
  readonly utxoRoot: string;
  readonly txRoot: string;
  readonly transitionTraceRoot: string;
  readonly eventToStepRoot: string;
  readonly transitionTraceMembers: readonly RetainedTransitionTraceMember[];
  readonly eventToStepMembers: readonly RetainedEventToStepMember[];
  readonly transitionStepCount: number;
  readonly totalFees: bigint;
  readonly ledgerDelta: LedgerDelta;
  readonly selectedBaseUtxosRoot: string;
  readonly nativeMpfReplay: NativeMpfReplayBuild;
  readonly workerInput: WorkerInput;
  readonly nativeMpfHandle?: NativeMpfPromotion["handle"];
  /** The commit anchor the end time was planned under (`commitEventHorizon`). */
  readonly commitAnchor?: CommitAnchor;
  readonly blockEndTimeCapMs?: number;
};

/** The transaction-backed submission boundary, including separate coverage and commit clocks. */
type TransactionBlock = SubmitDepositOnlyCommitInput & {
  readonly processedMempoolTxs: readonly TxTable.EntryWithTimeStamp[];
  readonly mempoolTxHashes: readonly Buffer[];
  readonly mempoolTxSourceTable: string;
  readonly sizeOfProcessedTxs: number;
};

/** A normal-only successor at the first header's fixed block time. */
export type CommitContinuation = Pick<
  TransactionBlock,
  | "seal"
  | "measuredDa"
  | "utxoRoot"
  | "txRoot"
  | "transitionTraceRoot"
  | "eventToStepRoot"
  | "transitionTraceMembers"
  | "eventToStepMembers"
  | "transitionStepCount"
  | "totalFees"
  | "ledgerDelta"
  | "selectedBaseUtxosRoot"
  | "nativeMpfReplay"
  | "processedMempoolTxs"
  | "mempoolTxHashes"
  | "sizeOfProcessedTxs"
>;

export type SubmitTxBackedCommitInput = TransactionBlock & {
  readonly continuations?: readonly CommitContinuation[];
};
