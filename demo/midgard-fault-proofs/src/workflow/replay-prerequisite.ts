import {
  EventKey,
  type EventKey as EventKeyValue,
  WITHDRAWAL_MISTAG_VIOLATION_ID,
} from "@al-ft/midgard-sdk/core";
import {
  DOUBLE_WITHDRAW_VIOLATION_ID,
  FABRICATED_DEPOSIT_VIOLATION_ID,
  FABRICATED_WITHDRAWAL_VIOLATION_ID,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import {
  eventKeyFingerprint,
  type SourceEventRecord,
} from "../transition-trace/reconstruct.transition-trace-reconstruction.js";
import {
  admittedCanonicalViolationDetections,
  type CanonicalViolationDetection,
} from "./classification.classify-canonical-block-violations.js";
import { FRAUD_PROOF_CLASSIFICATION_RULES } from "./classification.fraud-proof-classification-rules.js";
import {
  compareEventOrder,
  detectionEventOrder,
  eventOrder,
} from "./detection-subject.js";

export type ReplayPrerequisite =
  | "accepted_terminal"
  | "matching_source_origin"
  | "present_source_origin"
  | "present_spend_input"
  | "prior_transition_effect"
  | "representable_field_shape"
  | "representable_validity_flag";

export type ReplayPrerequisiteFailure = Readonly<{
  headerHash: string;
  eventKeyCbor: string;
  prerequisite: ReplayPrerequisite;
}>;

/** Completed findings survive when another event leaves a proof's domain. */
export class CanonicalReplayPrerequisiteError extends Error {
  constructor(
    readonly failures: readonly ReplayPrerequisiteFailure[],
    readonly detections: readonly CanonicalViolationDetection[] = [],
  ) {
    super(
      `Canonical replay prerequisites are unresolved: ${JSON.stringify(failures)}`,
    );
    this.name = "CanonicalReplayPrerequisiteError";
    this.failures = Object.freeze(
      failures.map((failure) => Object.freeze({ ...failure })),
    );
    this.detections = Object.freeze(
      detections.map((detection) => Object.freeze({ ...detection })),
    );
    Object.freeze(this);
  }
}

export const replayPrerequisiteFailure = (
  headerHash: string,
  eventKey: EventKeyValue,
  prerequisite: ReplayPrerequisite,
): CanonicalReplayPrerequisiteError =>
  new CanonicalReplayPrerequisiteError([
    Object.freeze({
      headerHash,
      eventKeyCbor: Data.to(eventKey, EventKey),
      prerequisite,
    }),
  ]);

export const completeReplayFindings = <T extends CanonicalViolationDetection>(
  detections: readonly T[],
  failures: readonly ReplayPrerequisiteFailure[],
): readonly T[] => {
  if (failures.length > 0)
    throw new CanonicalReplayPrerequisiteError(failures, detections);
  return detections;
};

export const replayCollector = <T extends CanonicalViolationDetection>() => {
  const detections: T[] = [];
  const partialDetections: CanonicalViolationDetection[] = [];
  const failures: ReplayPrerequisiteFailure[] = [];
  let fatal: { readonly reason: unknown } | undefined;
  return {
    add: (finding: T) => {
      detections.push(finding);
    },
    fail: (reason: unknown) => {
      if (reason instanceof CanonicalReplayPrerequisiteError) {
        partialDetections.push(...reason.detections);
        failures.push(...reason.failures);
      } else fatal ??= { reason };
    },
    findings: (): readonly T[] => {
      if (fatal !== undefined) throw fatal.reason;
      if (failures.length > 0)
        throw new CanonicalReplayPrerequisiteError(failures, [
          ...detections,
          ...partialDetections,
        ]);
      return detections;
    },
  };
};

/**
 * Collect every candidate, while keeping ordinary corruption/acquisition
 * errors fatal: every candidate runs, and the first fatal error in candidate
 * order is the one thrown. Candidates run one at a time; each may hold copies
 * of the block's ledger, and the work is CPU-bound, so running them together
 * would multiply peak memory for no gain.
 */
export const collectReplayFindingBatches = async <
  C,
  T extends CanonicalViolationDetection,
>(
  candidates: readonly C[],
  detect: (candidate: C, index: number) => Promise<readonly T[]>,
): Promise<readonly T[]> => {
  const collector = replayCollector<T>();
  for (const [index, candidate] of candidates.entries()) {
    try {
      for (const finding of await detect(candidate, index))
        collector.add(finding);
    } catch (error) {
      collector.fail(error);
    }
  }
  return collector.findings();
};

export const collectReplayFindings = <C, T extends CanonicalViolationDetection>(
  candidates: readonly C[],
  detect: (candidate: C, index: number) => Promise<T | null>,
): Promise<readonly T[]> =>
  collectReplayFindingBatches(candidates, async (candidate, index) => {
    const finding = await detect(candidate, index);
    return finding === null ? [] : [finding];
  });

/** A payable withdrawal of an output the replayed ledger lacks is exactly what
 * the same-block withdrawal families prove: a mistagged leaf, or the second
 * payable leaf of a double withdrawal. Both address the committed leaf index. */
const withdrawalPrerequisiteCovered = (
  evidence: CanonicalBlockEvidence,
  entry: CanonicalBlockEvidence["reconstruction"]["withdrawals"][number],
  detections: readonly CanonicalViolationDetection[],
): boolean => {
  const leaf = evidence.reconstruction.withdrawals.indexOf(entry);
  if (leaf < 0) return false;
  return detections.some((detection) => {
    if (detection.headerHash !== evidence.headerHash) return false;
    if (detection.violationId === DOUBLE_WITHDRAW_VIOLATION_ID) {
      const [, first, second] = detection.detectionId.split(":");
      return first === leaf.toString() || second === leaf.toString();
    }
    return (
      detection.violationId === WITHDRAWAL_MISTAG_VIOLATION_ID &&
      detection.position === BigInt(leaf)
    );
  });
};

/**
 * Decision 0007 (`docs/fault-proofs/decisions/0007-operator-owned-event-validity.md`):
 * a committed deposit or withdrawal leaf whose L1 origin is absent, or whose
 * authentic origin differs in content, *is* the fabricated-family fraud. The
 * replay cannot project such a leaf, so it records a prerequisite, and only the
 * finding owed to that family — at this leaf's own committed position — may
 * discharge it.
 *
 * The replay itself cannot classify the leaf's origin. The fabricated family
 * does, against the authenticated event-history list and its immutable Order
 * facts (`classifyFabricatedDepositFault` and its withdrawal twin): an identity
 * absent from the current list is nonexistent, a listed Order whose inclusion
 * time lies outside the header's window is ineligible, and an eligible Order
 * whose content differs from the commitment is a content mismatch. An eligible
 * Order whose content matches yields no finding, so this prerequisite stays
 * undischarged and the block fails closed instead of being convicted.
 *
 * Forced-transaction origins have no fabricated family, so 0007 does not reach
 * them and they never take this route.
 */
const fabricatedSourceOriginCovered = (
  evidence: CanonicalBlockEvidence,
  source: SourceEventRecord | undefined,
  detections: readonly CanonicalViolationDetection[],
): boolean => {
  const family =
    source?.phase === "Deposit"
      ? {
          leaves: evidence.reconstruction.deposits as readonly unknown[],
          violationId: FABRICATED_DEPOSIT_VIOLATION_ID as string,
        }
      : source?.phase === "Withdrawal"
        ? {
            leaves: evidence.reconstruction.withdrawals as readonly unknown[],
            violationId: FABRICATED_WITHDRAWAL_VIOLATION_ID as string,
          }
        : undefined;
  if (family === undefined) return false;
  const leaf = family.leaves.indexOf(source!.entry);
  if (leaf < 0) return false;
  return detections.some(
    (detection) =>
      detection.headerHash === evidence.headerHash &&
      detection.violationId === family.violationId &&
      detection.position === BigInt(leaf),
  );
};

/**
 * Whether a registered finding convicts a transition at or before the event
 * the replay could not open, on the block's one event order: the authenticated
 * transition trace's `step_index`, the order the replay walks and so the order
 * prerequisite failures arise in, independent of the committed
 * `event_to_step`. Any such finding makes the block
 * removable, and selection orders on the same axis, so the chosen proof is
 * never later than the unopened event and no earlier fault the replay did
 * not reach can hide behind it (`docs/spec/protocol-decisions.md#proof-selection`). The order comes only from each
 * finding's declared subject events, never from its position or violation id,
 * and an advisory finding without a classification rule never discharges.
 */
const coveredAtOrBefore = (
  evidence: CanonicalBlockEvidence,
  failure: ReplayPrerequisiteFailure,
  detections: readonly CanonicalViolationDetection[],
): boolean => {
  const limit = (() => {
    try {
      return eventOrder(evidence.reconstruction, failure.eventKeyCbor);
    } catch {
      return undefined;
    }
  })();
  if (limit === undefined) return false;
  return admittedCanonicalViolationDetections(evidence, detections).some(
    (detection) =>
      detection.headerHash === evidence.headerHash &&
      FRAUD_PROOF_CLASSIFICATION_RULES.some((rule) =>
        rule.violationIds.some((id) => id === detection.violationId),
      ) &&
      compareEventOrder(
        detectionEventOrder(evidence.reconstruction, detection),
        limit,
      ) <= 0,
  );
};

/** Discharges a replay prerequisite, or fails closed. Deposit and withdrawal
 * events keep their decision-0007 coverage; normal and forced transactions are
 * covered by any registered finding at or before them. */
export const assertReplayPrerequisiteCovered = (
  evidence: CanonicalBlockEvidence,
  failure: ReplayPrerequisiteFailure,
  detections: readonly CanonicalViolationDetection[],
): void => {
  if (failure.headerHash !== evidence.headerHash)
    throw new CanonicalReplayPrerequisiteError([failure]);
  const eventKey = Data.from(failure.eventKeyCbor, EventKey);
  const source = evidence.reconstruction.sourceEventsByFingerprint.get(
    eventKeyFingerprint(eventKey),
  );
  if (
    failure.prerequisite === "present_source_origin" ||
    failure.prerequisite === "matching_source_origin"
  ) {
    if (fabricatedSourceOriginCovered(evidence, source, detections)) return;
    throw new CanonicalReplayPrerequisiteError([failure]);
  }
  if (source?.phase === "Deposit" || source?.phase === "Withdrawal") {
    if (failure.prerequisite === "prior_transition_effect") {
      if (
        detections.some(
          (detection) =>
            detection.headerHash === evidence.headerHash &&
            detection.violationId === "transition-trace" &&
            detection.provenTransitionEventKeyCbor === failure.eventKeyCbor,
        )
      )
        return;
      // A deposit whose output the ledger already holds repeats an event an
      // earlier block applied. That event is not eligible in this block's
      // window, so the fabricated-deposit finding at this leaf convicts it:
      // ineligible while its Order is listed, nonexistent once it retired.
      if (
        source.phase === "Deposit" &&
        fabricatedSourceOriginCovered(evidence, source, detections)
      )
        return;
      throw new CanonicalReplayPrerequisiteError([failure]);
    }
    if (
      source.phase === "Withdrawal" &&
      failure.prerequisite === "present_spend_input" &&
      withdrawalPrerequisiteCovered(evidence, source.entry, detections)
    )
      return;
    throw new CanonicalReplayPrerequisiteError([failure]);
  }
  if (source === undefined || !coveredAtOrBefore(evidence, failure, detections))
    throw new CanonicalReplayPrerequisiteError([failure]);
};
