import * as SDK from "@al-ft/midgard-sdk/core";

type EventCommitmentRoots = Pick<
  SDK.MakeHeaderTransitionCommitmentsInput,
  | "withdrawalsRoot"
  | "forcedTransactionsRoot"
  | "transactionsRoot"
  | "depositsRoot"
  | "transitionTraceRoot"
  | "eventToStepRoot"
>;

type EventCommitmentCounts = Pick<
  SDK.MakeHeaderTransitionCommitmentsInput,
  | "withdrawalCount"
  | "forcedTransactionCount"
  | "l2TransactionCount"
  | "depositCount"
>;

export const makeEventCommitments = (
  roots: EventCommitmentRoots,
  counts: EventCommitmentCounts,
) =>
  SDK.makeHeaderTransitionCommitmentsProgram({
    ...roots,
    ...counts,
  });
