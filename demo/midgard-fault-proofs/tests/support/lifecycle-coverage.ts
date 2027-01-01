import { expect } from "vitest";

import { type CompleteSignedTransactionMeasurement } from "./emulator/measurement.js";

const COMPLETE_LIFECYCLE_BASE_SCENARIOS = Object.freeze([
  "wrongful_acceptance_success",
  "wrongful_forced_rejection_success",
  "honest_accepted_block_refusal",
  "honest_forced_rejection_refusal",
  "reason_or_subject_coordinate_mutation",
  "permanent_proof_token_and_descendant_removal",
  "maximum_supported_evidence",
] as const);

type CompleteLifecycleBaseScenario =
  (typeof COMPLETE_LIFECYCLE_BASE_SCENARIOS)[number];

type CompleteLifecycleCoverage = {
  readonly reasonArms: readonly string[];
  readonly successfulDirectionByReason: Readonly<
    Record<string, readonly ("accepted_invalid" | "forced_rejection_wrong")[]>
  >;
  readonly scenarios: readonly CompleteLifecycleBaseScenario[];
  readonly authenticatedSeamsMutated: readonly string[];
  readonly cancelledPhysicalSteps: readonly string[];
  readonly resumedAfterCheckpoint: boolean;
  readonly adjacentOverBoundRefused: boolean;
};

const missingFrom = (
  expected: readonly string[],
  actual: readonly string[],
): readonly string[] => {
  const observed = new Set(actual);
  return expected.filter((item) => !observed.has(item));
};

/** Shared gate used by family lifecycle suites; throws with every omission. */
export const assertCompleteLifecycleCoverage = ({
  coverage,
  expectedReasonArms,
  authenticationSeams,
  cancellablePhysicalSteps,
  resumable,
  hasAdjacentConsensusBound,
}: {
  readonly coverage: CompleteLifecycleCoverage;
  readonly expectedReasonArms: readonly string[];
  readonly authenticationSeams: readonly string[];
  readonly cancellablePhysicalSteps: readonly string[];
  readonly resumable: boolean;
  readonly hasAdjacentConsensusBound: boolean;
}): void => {
  const failures: string[] = [];
  const missingReasons = missingFrom(expectedReasonArms, coverage.reasonArms);
  if (missingReasons.length > 0)
    failures.push(`reason arms: ${missingReasons.join(", ")}`);
  for (const reason of expectedReasonArms) {
    const directions = coverage.successfulDirectionByReason[reason] ?? [];
    const missingDirections = missingFrom(
      ["accepted_invalid", "forced_rejection_wrong"],
      directions,
    );
    if (missingDirections.length > 0) {
      failures.push(
        `${reason} success directions: ${missingDirections.join(", ")}`,
      );
    }
  }
  const missingScenarios = missingFrom(
    COMPLETE_LIFECYCLE_BASE_SCENARIOS,
    coverage.scenarios,
  );
  if (missingScenarios.length > 0)
    failures.push(`scenarios: ${missingScenarios.join(", ")}`);
  const missingSeams = missingFrom(
    authenticationSeams,
    coverage.authenticatedSeamsMutated,
  );
  if (missingSeams.length > 0)
    failures.push(`authentication seams: ${missingSeams.join(", ")}`);
  const missingCancels = missingFrom(
    cancellablePhysicalSteps,
    coverage.cancelledPhysicalSteps,
  );
  if (missingCancels.length > 0)
    failures.push(`cancel steps: ${missingCancels.join(", ")}`);
  if (resumable && !coverage.resumedAfterCheckpoint)
    failures.push("checkpoint resume");
  if (hasAdjacentConsensusBound && !coverage.adjacentOverBoundRefused) {
    failures.push("adjacent-over-bound refusal");
  }
  if (failures.length > 0) {
    throw new Error(
      `incomplete fault-proof lifecycle coverage: ${failures.join("; ")}`,
    );
  }
};

export type LifecycleDirection =
  CompleteLifecycleCoverage["successfulDirectionByReason"][string][number];

/**
 * Accumulates what a lifecycle suite actually exercised while it runs, so the
 * closing `assertCompleteLifecycleCoverage` call reports observed coverage
 * rather than a pre-filled record.
 */
export const createLifecycleCoverageRecorder = () => {
  const reasonArms = new Set<string>();
  const directions = new Map<string, Set<LifecycleDirection>>();
  const scenarios = new Set<CompleteLifecycleBaseScenario>();
  const seams = new Set<string>();
  const cancelled = new Set<string>();
  let resumedAfterCheckpoint = false;
  let adjacentOverBoundRefused = false;
  return {
    /** A reason arm was exercised; with a direction, it completed to a proof. */
    reason(reason: string, direction?: LifecycleDirection): void {
      reasonArms.add(reason);
      if (direction !== undefined) {
        const observed =
          directions.get(reason) ?? new Set<LifecycleDirection>();
        observed.add(direction);
        directions.set(reason, observed);
      }
    },
    scenario(scenario: CompleteLifecycleBaseScenario): void {
      scenarios.add(scenario);
    },
    seamMutated(seam: string): void {
      seams.add(seam);
    },
    cancelled(step: string): void {
      cancelled.add(step);
    },
    resumed(): void {
      resumedAfterCheckpoint = true;
    },
    adjacentOverBoundRefused(): void {
      adjacentOverBoundRefused = true;
    },
    snapshot(): CompleteLifecycleCoverage {
      return {
        reasonArms: [...reasonArms],
        successfulDirectionByReason: Object.fromEntries(
          [...directions.entries()].map(([reason, observed]) => [
            reason,
            [...observed],
          ]),
        ),
        scenarios: [...scenarios],
        authenticatedSeamsMutated: [...seams],
        cancelledPhysicalSteps: [...cancelled],
        resumedAfterCheckpoint,
        adjacentOverBoundRefused,
      };
    },
  };
};

export const record = (
  name: string,
  measurement: CompleteSignedTransactionMeasurement,
): void => {
  // Chunk publications and reference-script publications run no script; every
  // transaction that does must have been evaluated locally.
  if (measurement.redeemerCount > 0) {
    expect(measurement.executionMemory, name).toBeGreaterThan(0n);
    expect(measurement.executionSteps, name).toBeGreaterThan(0n);
  }
};
