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
  RetainedValidationTraceMember,
} from "../../mpf/index.js";
import type { ContractDeploymentIdentityValue } from "../../services/midgard-contracts.load-reference-script-auth-validator.js";
import type { WorkerInput } from "../utils/commit-block-header.js";
import type { CommitSubmissionHooks } from "./submission-hooks.js";

/** The user-event-only submission boundary, including separate coverage and commit clocks. */
export type SubmitDepositOnlyCommitInput = CommitSubmissionHooks & {
  readonly seal?: DaBlobClient["seal"];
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
  readonly validationTracesRoot: string;
  readonly transitionTraceMembers: readonly RetainedTransitionTraceMember[];
  readonly eventToStepMembers: readonly RetainedEventToStepMember[];
  readonly validationTraceMembers: readonly RetainedValidationTraceMember[];
  readonly transitionStepCount: number;
  readonly validationTraceCount: number;
  readonly totalFees: bigint;
  readonly ledgerDelta: LedgerDelta;
  readonly selectedBaseUtxosRoot: string;
  readonly nativeMpfReplay: NativeMpfReplayBuild;
  readonly workerInput: WorkerInput;
  /** The commit anchor the end time was planned under (`commitEventHorizon`). */
  readonly commitAnchor?: CommitAnchor;
  readonly blockEndTimeCapMs?: number;
};

/** The transaction-backed submission boundary, including separate coverage and commit clocks. */
export type SubmitTxBackedCommitInput = SubmitDepositOnlyCommitInput & {
  readonly processedMempoolTxs: readonly TxTable.EntryWithTimeStamp[];
  readonly mempoolTxHashes: readonly Buffer[];
  readonly mempoolTxSourceTable: string;
  readonly sizeOfProcessedTxs: number;
};
