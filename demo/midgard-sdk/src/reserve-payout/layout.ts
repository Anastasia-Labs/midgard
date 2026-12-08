import type {
  EventHistoryBatchAction,
  EventHistoryRemovalSegment,
} from "../user-events/history.js";

export type AbsorbDepositsBatchLayout = {
  readonly hubRefInputIndex: bigint;
  readonly confirmedRefInputIndex: bigint;
  readonly consolidatedReserveOutputIndex: bigint;
  readonly segments: readonly EventHistoryRemovalSegment[];
  readonly action: EventHistoryBatchAction;
  readonly burnRedeemerIndex: bigint;
  readonly retirementWithdrawalRedeemerIndex: bigint;
  readonly listWithdrawalRedeemerIndex: bigint;
};

export type SettleWithdrawalsBatchLayout = {
  readonly hubRefInputIndex: bigint;
  readonly confirmedRefInputIndex: bigint;
  readonly fundsOutputIndices: readonly bigint[];
  readonly reserveOutputIndices: readonly bigint[];
  readonly segments: readonly EventHistoryRemovalSegment[];
  readonly action: EventHistoryBatchAction;
  readonly burnRedeemerIndex: bigint;
  readonly retirementWithdrawalRedeemerIndex: bigint;
  readonly listWithdrawalRedeemerIndex: bigint;
  readonly reserveObserverWithdrawalRedeemerIndex: bigint | null;
};

export type ConsolidateReserveLayout = {
  readonly hubRefInputIndex: bigint;
  readonly reserveInputIndices: readonly bigint[];
  readonly reserveOutputIndices: readonly bigint[];
  readonly reserveObserverWithdrawalRedeemerIndex: bigint;
};
