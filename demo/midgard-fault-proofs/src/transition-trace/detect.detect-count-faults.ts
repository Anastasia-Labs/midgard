import type * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";

import { TransitionTraceChallengerError } from "./errors.js";
import { type TransitionL2ReplayMaterial } from "./proof-material.js";
import {
  eventKeyFingerprint,
  type SourceEventRecord,
  type TransitionTraceReconstruction,
} from "./reconstruct.transition-trace-reconstruction.js";
import type {
  OmittedDueL1EventEvidence,
  OutOfWindowSourceEventEvidence,
} from "./witnesses.build-omitted-due-l1-event-fault.js";
import {
  buildCountFault,
  buildTransitionFaultProof,
} from "./witnesses.build-out-of-window-source-event-fault.js";
import { rootCountProof } from "./witnesses.build-source-membership-proof.js";
import {
  buildTraceBoundaryFault,
  type L2TransactionTransitionEvidence,
  type ValidDepositTransitionEvidence,
  type ValidWithdrawalTransitionEvidence,
} from "./witnesses.build-source-non-membership-proof.js";

/**
 * The complete set of fault kinds `detectTransitionTraceFaults` can report,
 * as a runtime tuple rather than a bare union — so closure-contract tests can
 * enumerate it directly instead of hand-copying the kind list. Add new kinds
 * here (the type below is derived from this array, not the reverse).
 */
export const TRANSITION_TRACE_FAULT_KINDS = [
  "traceBoundary",
  "traceLink",
  "eventToStepMismatch",
  "sourceMembershipMismatch",
  "invalidOneStepTransition",
  "omittedDueL1Event",
  "duplicateTraceEvent",
  "outOfWindowSourceEvent",
  "countFault",
  "stepFeeFault",
] as const;

export type TransitionTraceFaultKind =
  (typeof TRANSITION_TRACE_FAULT_KINDS)[number];

export type TransitionTraceDetection =
  | {
      readonly buildable: true;
      readonly kind: TransitionTraceFaultKind;
      readonly invariant: string;
      readonly diagnostic: string;
      readonly fault: SDKFraudProof.TransitionFault;
      readonly proof: SDKFraudProof.TransitionFaultProof;
      /** An accepted-transaction replay's field items and ledger witnesses. */
      readonly l2Replay?: TransitionL2ReplayMaterial;
    }
  | {
      readonly buildable: false;
      readonly kind: TransitionTraceFaultKind;
      readonly invariant: string;
      readonly diagnostic: string;
      readonly reason: string;
    };

export type TransitionTraceDetectionEvidence = {
  readonly depositTransitions?: readonly (ValidDepositTransitionEvidence & {
    readonly stepIndex: bigint;
  })[];
  readonly withdrawalTransitions?: readonly (ValidWithdrawalTransitionEvidence & {
    readonly stepIndex: bigint;
  })[];
  readonly omittedDueL1Events?: readonly OmittedDueL1EventEvidence[];
  readonly outOfWindowSourceEvents?: readonly OutOfWindowSourceEventEvidence[];
  /**
   * Authenticated ledger mutation witnesses for L2 and accepted forced
   * transaction steps whose committed post-root is disputed. Retained DA
   * authenticates the transaction and its field preimages, but does not
   * contain the predecessor ledger tree needed to derive these proofs
   * automatically.
   */
  readonly l2TransactionTransitions?: readonly (L2TransactionTransitionEvidence & {
    readonly stepIndex: bigint;
  })[];
};

export const detection = ({
  reconstruction,
  kind,
  invariant,
  diagnostic,
  fault,
  l2Replay,
}: {
  readonly reconstruction: TransitionTraceReconstruction;
  readonly kind: TransitionTraceFaultKind;
  readonly invariant: string;
  readonly diagnostic: string;
  readonly fault: SDKFraudProof.TransitionFault;
  readonly l2Replay?: TransitionL2ReplayMaterial;
}): TransitionTraceDetection => ({
  buildable: true,
  kind,
  invariant,
  diagnostic,
  fault,
  proof: buildTransitionFaultProof({ reconstruction, fault }),
  ...(l2Replay === undefined ? {} : { l2Replay }),
});

const unsupportedDetection = ({
  kind,
  invariant,
  diagnostic,
  reason,
}: {
  readonly kind: TransitionTraceFaultKind;
  readonly invariant: string;
  readonly diagnostic: string;
  readonly reason: string;
}): TransitionTraceDetection => ({
  buildable: false,
  kind,
  invariant,
  diagnostic,
  reason,
});

export const maybeUnsupported = async (
  build: () => Promise<TransitionTraceDetection>,
  fallback: Omit<
    Extract<TransitionTraceDetection, { buildable: false }>,
    "buildable"
  >,
): Promise<TransitionTraceDetection> => {
  try {
    return await build();
  } catch (error) {
    if (
      error instanceof TransitionTraceChallengerError &&
      error.code === "unsupportedWitness"
    ) {
      return unsupportedDetection({
        ...fallback,
        reason: error.message,
      });
    }
    throw error;
  }
};

export type OrderedTrace = readonly {
  readonly step: SDK.TransitionStep;
  readonly fingerprint: string;
  readonly source: SourceEventRecord | undefined;
}[];

// Keep this projection local to a single scan. The structural checks walk
// the same steps in different passes to preserve fault ordering.
export const orderedTrace = (
  reconstruction: TransitionTraceReconstruction,
): OrderedTrace =>
  [...reconstruction.transitionTrace]
    .sort((left, right) =>
      left.key < right.key ? -1 : left.key > right.key ? 1 : 0,
    )
    .map(({ value: step }) => {
      const fingerprint = eventKeyFingerprint(step.event_key);
      return {
        step,
        fingerprint,
        source: reconstruction.sourceEventsByFingerprint.get(fingerprint),
      };
    });

export const detectCountFaults = (
  reconstruction: TransitionTraceReconstruction,
): readonly TransitionTraceDetection[] => {
  const header = reconstruction.header;
  const detections: TransitionTraceDetection[] = [];
  const expectedTotal =
    header.withdrawalCount +
    header.forcedTransactionCount +
    header.l2TransactionCount +
    header.depositCount;
  if (header.totalEventCount !== expectedTotal) {
    const fault = buildCountFault("HeaderTotalCountMismatch");
    detections.push(
      detection({
        reconstruction,
        kind: "countFault",
        invariant: "header_total_event_count",
        diagnostic: `HeaderV1 total_event_count ${header.totalEventCount.toString()} does not equal source count sum ${expectedTotal.toString()}.`,
        fault,
      }),
    );
  }
  if (header.transitionStepCount !== header.totalEventCount) {
    const fault = buildCountFault("HeaderTransitionStepCountMismatch");
    detections.push(
      detection({
        reconstruction,
        kind: "countFault",
        invariant: "header_transition_step_count",
        diagnostic: `HeaderV1 transition_step_count ${header.transitionStepCount.toString()} does not equal total_event_count ${header.totalEventCount.toString()}.`,
        fault,
      }),
    );
  }
  const rootCountChecks = [
    {
      invariant: "withdrawals_root_count",
      root: reconstruction.rootData.withdrawals,
      expected: header.withdrawalCount,
      witness: {
        SourceRootCountMismatch: {
          proof: rootCountProof(reconstruction.rootData.withdrawals),
        },
      } satisfies SDKFraudProof.CountFaultWitness,
    },
    {
      invariant: "forced_transactions_root_count",
      root: reconstruction.rootData.forcedTransactions,
      expected: header.forcedTransactionCount,
      witness: {
        SourceRootCountMismatch: {
          proof: rootCountProof(reconstruction.rootData.forcedTransactions),
        },
      } satisfies SDKFraudProof.CountFaultWitness,
    },
    {
      invariant: "transactions_root_count",
      root: reconstruction.rootData.transactions,
      expected: header.l2TransactionCount,
      witness: {
        SourceRootCountMismatch: {
          proof: rootCountProof(reconstruction.rootData.transactions),
        },
      } satisfies SDKFraudProof.CountFaultWitness,
    },
    {
      invariant: "deposits_root_count",
      root: reconstruction.rootData.deposits,
      expected: header.depositCount,
      witness: {
        SourceRootCountMismatch: {
          proof: rootCountProof(reconstruction.rootData.deposits),
        },
      } satisfies SDKFraudProof.CountFaultWitness,
    },
    {
      invariant: "event_to_step_root_count",
      root: reconstruction.rootData.eventToStep,
      expected: header.totalEventCount,
      witness: {
        EventToStepRootCountMismatch: {
          proof: rootCountProof(reconstruction.rootData.eventToStep),
        },
      } satisfies SDKFraudProof.CountFaultWitness,
    },
    {
      invariant: "transition_trace_root_count",
      root: reconstruction.rootData.transitionTrace,
      expected: header.transitionStepCount,
      witness: {
        TransitionTraceRootCountMismatch: {
          proof: rootCountProof(reconstruction.rootData.transitionTrace),
        },
      } satisfies SDKFraudProof.CountFaultWitness,
    },
  ] as const;
  for (const check of rootCountChecks) {
    if (check.root.count !== check.expected) {
      detections.push(
        detection({
          reconstruction,
          kind: "countFault",
          invariant: check.invariant,
          diagnostic: `${check.invariant} committed count ${check.root.count.toString()} does not match header count ${check.expected.toString()}.`,
          fault: buildCountFault(check.witness),
        }),
      );
    }
  }
  return detections;
};

export const detectTraceBoundaryFaults = async (
  reconstruction: TransitionTraceReconstruction,
): Promise<readonly TransitionTraceDetection[]> => {
  const detections: TransitionTraceDetection[] = [];
  const first = reconstruction.traceByStepIndex.get(0n);
  if (
    first !== undefined &&
    (first.value.pre_utxos_root !== reconstruction.header.prevUtxosRoot ||
      first.value.pre_fees_collected !== 0n)
  ) {
    const rootMismatch =
      first.value.pre_utxos_root !== reconstruction.header.prevUtxosRoot;
    detections.push(
      detection({
        reconstruction,
        kind: "traceBoundary",
        invariant: rootMismatch
          ? "trace_start_prev_utxos_root"
          : "trace_start_pre_fees_collected",
        diagnostic: rootMismatch
          ? `Trace step 0 pre_utxos_root ${first.value.pre_utxos_root} does not equal header.prev_utxos_root ${reconstruction.header.prevUtxosRoot}.`
          : `Trace step 0 pre_fees_collected ${first.value.pre_fees_collected.toString()} does not equal 0.`,
        fault: await buildTraceBoundaryFault({
          reconstruction,
          side: "TraceStart",
          stepIndex: 0n,
        }),
      }),
    );
  }
  const lastIndex = reconstruction.header.transitionStepCount - 1n;
  const last =
    lastIndex >= 0n
      ? reconstruction.traceByStepIndex.get(lastIndex)
      : undefined;
  if (
    last !== undefined &&
    (last.value.post_utxos_root !== reconstruction.header.utxosRoot ||
      last.value.post_fees_collected !== reconstruction.header.totalFees)
  ) {
    const rootMismatch =
      last.value.post_utxos_root !== reconstruction.header.utxosRoot;
    detections.push(
      detection({
        reconstruction,
        kind: "traceBoundary",
        invariant: rootMismatch
          ? "trace_end_utxos_root"
          : "trace_end_total_fees",
        diagnostic: rootMismatch
          ? `Last trace step post_utxos_root ${last.value.post_utxos_root} does not equal header.utxos_root ${reconstruction.header.utxosRoot}.`
          : `Last trace step post_fees_collected ${last.value.post_fees_collected.toString()} does not equal header.total_fees ${reconstruction.header.totalFees.toString()}.`,
        fault: await buildTraceBoundaryFault({
          reconstruction,
          side: "TraceEnd",
          stepIndex: lastIndex,
        }),
      }),
    );
  }
  return detections;
};
