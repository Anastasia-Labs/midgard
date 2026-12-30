import type { WorkflowActuationPermitController } from "@al-ft/midgard-fault-proofs/workflow/actuation-permit";
import type { HeaderDecision } from "@al-ft/midgard-fault-proofs/workflow/header-classifier";
import { watcherSameCanonicalJson } from "@al-ft/midgard-replica/canonical-json";
import {
  type WatcherAuthenticatedStateQueueObservation,
  type WatcherStateQueueHeaderObservation,
} from "@al-ft/midgard-replica/state-queue";

import { classificationMissRecorder } from "./fault-decision-bridge.classification-miss.js";
import {
  classificationPass,
  verifiedHeaders,
} from "./fault-decision-bridge.classification-pass.js";
import { verificationRecorder } from "./fault-decision-bridge.classification-record.js";
import { decisionHolds } from "./fault-decision-bridge.decision-holds.js";
import { skippedHeadersRecorder } from "./fault-decision-bridge.matured-headers.js";
import { preservesPendingTargetEvidence } from "./fault-decision-bridge.preserves-pending-target-evidence.js";
import {
  assertExactFinalizedHeaderOrder,
  authenticatedHeaderObservation,
  type BridgeApplication,
  type BridgeDependencies,
  FAULT_TARGET_CHANGED,
  observationPreservesTarget,
  preservesObservationAuthority,
  selectedTarget,
  WATCHER_FAULT_DECISION_BRIDGE_SCHEMA_VERSION,
  type WatcherFaultDecisionBridge,
  type WatcherFaultDecisionBridgeResult,
  WatcherFaultDecisionRetired,
  type WatcherFaultDecisionTarget,
} from "./fault-decision-bridge.selected-target.js";
import { type WatcherFaultProofDeadline } from "./fault-proof-supervisor.validate-job.js";

export const createBridge = (input: {
  readonly application: BridgeApplication;
  readonly dependencies: BridgeDependencies;
}): WatcherFaultDecisionBridge => {
  const hubOraclePolicyId = input.application.hubOraclePolicyId;
  let classificationEpoch = 0;
  let rollbackGeneration = 0;
  let observation: WatcherAuthenticatedStateQueueObservation | null = null;
  let target: WatcherFaultDecisionTarget | null = null;
  let targetDecision: HeaderDecision | null = null;
  let targetDeadline: WatcherFaultProofDeadline | null = null;
  let actuationController: WorkflowActuationPermitController | null = null;
  let serial: Promise<void> = Promise.resolve();
  type ClassificationBinding = Readonly<{
    predecessor: WatcherStateQueueHeaderObservation | undefined;
    deadline: WatcherFaultProofDeadline;
  }>;
  // Outlives a rollback: each finding is bound to its own L1 inclusion.
  const verified = verifiedHeaders();
  let targetClassification: ClassificationBinding | null = null;
  const misses = classificationMissRecorder(input.dependencies);
  const skippedRecorder = skippedHeadersRecorder(
    input.dependencies,
    misses,
    verified.find,
  );
  const holds = decisionHolds(input.dependencies);

  const invalidate = (reason: string): void => {
    input.dependencies.retainDecisionAuthorities(null);
    actuationController?.revoke(reason);
    input.dependencies.revokeAuthority(reason);
    actuationController = null;
    classificationEpoch += 1;
    rollbackGeneration += 1;
    observation = null;
    target = null;
    targetDecision = null;
    targetDeadline = null;
    targetClassification = null;
    skippedRecorder.reset();
  };

  /** Prepares `candidate` over its decided prefix. `failed` is the first header
   * failure, which postponed that header and every later one; the caller
   * reports it once the prefix is acted on. */
  const prepare = async (
    candidate: WatcherAuthenticatedStateQueueObservation,
  ): Promise<
    Readonly<{
      prepared: WatcherFaultDecisionBridgeResult;
      failed: Readonly<{ failure: unknown }> | null;
    }>
  > => {
    input.dependencies.assertObservation(candidate);
    if (candidate.hubOraclePolicyId !== hubOraclePolicyId) {
      throw new Error(
        "state-queue observation differs from the fault-proof deployment",
      );
    }
    // Exclude released and matured headers before any DA read.
    const merged =
      (await input.dependencies.mergedHeaders?.(candidate)) ?? new Map();
    const skipped = await skippedRecorder.recordAll(candidate, merged);
    const pendingAvailability =
      await input.dependencies.pendingAvailabilityHeaders?.(candidate, skipped);
    const allAvailable = (pendingAvailability?.size ?? 0) === 0;
    const token = ++classificationEpoch;
    assertExactFinalizedHeaderOrder(candidate);
    if (
      target !== null &&
      actuationController !== null &&
      !observationPreservesTarget(candidate, target)
    ) {
      // Revoked before its replay context goes: no retry runs without it.
      actuationController.revoke(FAULT_TARGET_CHANGED);
      actuationController = null;
      rollbackGeneration += 1;
      observation = null;
      target = null;
      targetDecision = null;
      targetDeadline = null;
    }
    const previous = observation;
    verified.retain(candidate);
    const pass = classificationPass(input, candidate, target, verified.entries);
    const sameQueueEvidence =
      target !== null &&
      previous !== null &&
      preservesObservationAuthority(previous, candidate) &&
      watcherSameCanonicalJson(
        previous.finalizedHeaders,
        candidate.finalizedHeaders,
      ) &&
      watcherSameCanonicalJson(
        previous.finalizedQueue,
        candidate.finalizedQueue,
      ) &&
      watcherSameCanonicalJson(
        previous.finalizedCorrectionLock,
        candidate.finalizedCorrectionLock,
      );
    const classifiedBindings = new Map<string, ClassificationBinding>();
    let reusedTargetDecision: HeaderDecision | null = null;
    const assertRetainedTargetAuthority = () => {
      if (target === null || actuationController === null)
        throw new Error("retained fault target authority changed");
      const identity = input.dependencies.assertActuationPermitIdentity({
        permit: actuationController.permit,
        category: target.category,
        rollbackGeneration: rollbackGeneration.toString(),
      });
      if (
        identity.authority !== "submission" ||
        identity.headerHash !== target.headerHash ||
        identity.decisionDigest !== target.decisionDigest
      )
        throw new Error(
          "retained classification cannot replace or revive fault submission authority",
        );
    };
    const queued = new Set(
      candidate.finalizedHeaders.map(({ headerHash }) => headerHash),
    );
    misses.retain(
      (headerHash) =>
        queued.has(headerHash) &&
        !skipped.has(headerHash) &&
        pendingAvailability?.get(headerHash) !== "pending",
    );
    const classifications: (HeaderDecision | null)[] = [];
    let more = false;
    let failed: { failure: unknown } | null = null;
    // The keeper is shared. Finish each parent before its child requests
    // the predecessor ledger, or both could replay the same block.
    for (const [index, header] of candidate.finalizedHeaders.entries()) {
      const { headerHash } = header;
      const availability = pendingAvailability?.get(headerHash);
      if (pass.shouldYield(index, availability === "pending")) {
        more = true;
        break;
      }
      if (skipped.has(headerHash) || misses.skippedPastHorizon(headerHash))
        continue;
      if (availability !== "pending") {
        const verification = verificationRecorder(
          input.dependencies,
          headerHash,
        );
        let verificationSubjectDigest: string | null = null;
        try {
          const admitted = authenticatedHeaderObservation(candidate, header);
          const authenticatedObservationDigest =
            await input.dependencies.observationDigest(admitted);
          verificationSubjectDigest = authenticatedObservationDigest;
          verification.start();
          const predecessor = await pass.predecessor(
            index,
            admitted.header.prevHeaderHash,
          );
          if (token !== classificationEpoch) {
            throw new WatcherFaultDecisionRetired(
              "state-queue authority changed before fault classification",
            );
          }
          if (
            allAvailable &&
            sameQueueEvidence &&
            target !== null &&
            targetDecision !== null &&
            targetClassification !== null &&
            headerHash === target.headerHash &&
            targetDecision.authenticatedObservationDigest ===
              authenticatedObservationDigest &&
            watcherSameCanonicalJson(
              targetClassification.predecessor ?? null,
              predecessor ?? null,
            ) &&
            watcherSameCanonicalJson(
              targetClassification.deadline,
              input.dependencies.deadlineForHeader(header),
            ) &&
            watcherSameCanonicalJson(
              targetClassification.deadline,
              targetDeadline,
            )
          ) {
            assertRetainedTargetAuthority();
            classifications.push(targetDecision);
            classifiedBindings.set(headerHash, targetClassification);
            reusedTargetDecision = targetDecision;
            continue;
          }
          misses.assertDue(headerHash, token);
          const decision = await pass.classify(
            {
              observation: admitted,
              stateQueueObservation: candidate,
              header,
              authenticatedObservationDigest,
              ...(predecessor === undefined ? {} : { predecessor }),
            },
            availability === "open_expired",
          );
          if (token !== classificationEpoch) {
            throw new WatcherFaultDecisionRetired(
              "state-queue authority changed during fault classification",
            );
          }
          misses.attempted(headerHash);
          if (decision !== null) {
            if (!pass.reused(decision)) {
              verification.recordDecision(
                authenticatedObservationDigest,
                decision,
              );
              if (decision.decision === "fault_detected")
                classifiedBindings.set(headerHash, {
                  predecessor,
                  deadline: input.dependencies.deadlineForHeader(header),
                });
              skippedRecorder.decided(headerHash, decision);
              misses.classified(headerHash);
            }
            classifications.push(decision);
            continue;
          }
          verification.record(authenticatedObservationDigest, "pending_da");
        } catch (error) {
          const miss = misses.resolve({
            error,
            observation: candidate,
            index,
            merged,
            verification,
            subjectDigest: verificationSubjectDigest,
          });
          if (miss.outcome === "skip") continue;
          // A miss postpones the remaining suffix. Keep an in-flight
          // target there on deferral, but never replace it on a failure.
          const held = target !== null && index <= pass.targetIndex;
          if (miss.outcome === "fail") {
            if (held || error instanceof WatcherFaultDecisionRetired)
              throw miss.failure;
            failed = { failure: miss.failure };
          } else if (held) {
            assertRetainedTargetAuthority();
            reusedTargetDecision = targetDecision;
            classifications.push(targetDecision);
          }
          break;
        }
      }
      // Availability is pending, or an expired challenge has no DA yet.
      if (
        observation !== null &&
        target !== null &&
        targetDecision?.decision === "fault_detected" &&
        actuationController !== null &&
        targetDeadline !== null &&
        target.headerHash === headerHash &&
        watcherSameCanonicalJson(
          targetDeadline,
          input.dependencies.deadlineForHeader(header),
        ) &&
        preservesPendingTargetEvidence(observation, candidate, target)
      ) {
        assertRetainedTargetAuthority();
        reusedTargetDecision = targetDecision;
        classifications.push(targetDecision);
      }
    }
    await holds.settle(candidate, classifications);
    const decisions = classifications.filter((decision) => decision !== null);
    for (const decision of decisions) {
      if (decision.decision === "fault_detected")
        await input.dependencies.append(decision);
    }
    if (token !== classificationEpoch) {
      throw new WatcherFaultDecisionRetired(
        "state-queue authority changed during decision append",
      );
    }
    input.dependencies.assertObservation(candidate);
    if (reusedTargetDecision !== null) assertRetainedTargetAuthority();
    const selected = selectedTarget({
      observation: candidate,
      decisions,
      merged: new Set(merged.keys()),
      onUnreproducedLock: holds.unreproducedLock,
      onProvenHeader: holds.provenHeader,
    });
    const selectedDecision =
      selected === null
        ? null
        : (decisions.find(
            (
              decision,
            ): decision is Extract<
              HeaderDecision,
              { readonly decision: "fault_detected" }
            > =>
              decision.decision === "fault_detected" &&
              decision.decisionDigest === selected.decisionDigest,
          ) ?? null);
    if (selected !== null && selectedDecision === null) {
      throw new Error(
        "selected fault target has no exact admitted classification decision",
      );
    }
    const selectedHeader =
      selected === null
        ? null
        : (candidate.finalizedHeaders.find(
            ({ headerHash }) => headerHash === selected.headerHash,
          ) ?? null);
    if (selected !== null && selectedHeader === null) {
      throw new Error(
        "selected fault target has no authenticated HeaderV1 observation",
      );
    }
    const selectedDeadline =
      selectedHeader === null
        ? null
        : input.dependencies.deadlineForHeader(selectedHeader);
    const preservesActuation =
      selected !== null &&
      target !== null &&
      selected.category === target.category &&
      selected.headerHash === target.headerHash &&
      selected.decisionDigest === target.decisionDigest &&
      selectedDeadline !== null &&
      targetDeadline !== null &&
      selectedDeadline.headerBlockTimeMs === targetDeadline.headerBlockTimeMs &&
      selectedDeadline.maturityAtMs === targetDeadline.maturityAtMs &&
      selectedDeadline.latestSafeStartAtMs ===
        targetDeadline.latestSafeStartAtMs &&
      actuationController !== null;
    if (
      !preservesActuation &&
      reusedTargetDecision !== null &&
      selectedDecision === reusedTargetDecision
    ) {
      throw new Error(
        "retained classification cannot mint replacement fault submission authority",
      );
    }
    if (!preservesActuation) {
      actuationController?.revoke(FAULT_TARGET_CHANGED);
      rollbackGeneration += 1;
      actuationController =
        selectedDecision === null
          ? null
          : input.dependencies.createActuationController(
              selectedDecision,
              rollbackGeneration.toString(),
            );
    }
    observation = candidate;
    target = selected;
    targetDecision = selectedDecision;
    targetDeadline = selectedDeadline;
    targetClassification =
      allAvailable && selected !== null
        ? (classifiedBindings.get(selected.headerHash) ?? null)
        : null;
    const prepared = Object.freeze({
      ...(more ? { more: true as const } : {}),
      observationDigest: candidate.observationDigest,
      decisionDigests: Object.freeze(
        decisions.map(({ decisionDigest }) => decisionDigest),
      ),
      target: selected,
    });
    input.dependencies.retainDecisionAuthorities(
      selected?.decisionDigest ?? null,
    );
    return { prepared, failed };
  };

  const serializedPrepare = (
    candidate: WatcherAuthenticatedStateQueueObservation,
    dispatch: boolean,
  ): Promise<WatcherFaultDecisionBridgeResult> => {
    const result = serial.then(async () => {
      let prepared: Awaited<ReturnType<typeof prepare>>;
      try {
        prepared = await prepare(candidate);
      } catch (error) {
        targetClassification = null;
        input.dependencies.retainDecisionAuthorities(
          target?.decisionDigest ?? null,
        );
        throw error;
      }
      // Keep reconciliation and its exact selected decision inside the same
      // serializer turn. A later prepare/rollback must not replace globals in
      // the gap between prepare resolution and enqueue.
      if (dispatch) {
        await holds.finishUntargeted();
        // A partial negative cannot settle a restored objective whose
        // classification is still in the suffix.
        if (!prepared.prepared.more || target !== null)
          await dispatchPrepared();
      }
      // A failed header is reported once the prefix before it is handled.
      if (prepared.failed !== null) throw prepared.failed.failure;
      return prepared.prepared;
    });
    serial = result.then(
      () => undefined,
      () => undefined,
    );
    return result;
  };

  const dispatchPrepared = (): Promise<void> | null => {
    if (observation === null) return null;
    input.dependencies.assertObservation(observation);
    return input.dependencies.requestProgress({
      observation,
      rollbackGeneration: rollbackGeneration.toString(),
      ...(targetDecision?.decision === "fault_detected" &&
      actuationController !== null &&
      targetDeadline !== null
        ? {
            fault: {
              decision: targetDecision,
              actuationPermit: actuationController.permit,
              deadline: targetDeadline,
            },
          }
        : {}),
    });
  };

  return Object.freeze({
    schemaVersion: WATCHER_FAULT_DECISION_BRIDGE_SCHEMA_VERSION,
    prepareForRecovery: async (candidate) =>
      await serializedPrepare(candidate, false),
    recoverExisting: async () => {
      const request = dispatchPrepared();
      if (request === null)
        throw new Error(
          "fault-proof recovery requires a fresh authenticated queue reconciliation",
        );
      await request;
      return input.dependencies.unfinishedObjectiveCount();
    },
    reconcileAndDispatch: async (candidate) =>
      await serializedPrepare(candidate, true),
    dispatchPrepared,
    readiness: () => [...misses.readiness(), ...holds.readiness()],
    invalidateForRollback: () => invalidate("native_chain_rollback"),
    invalidateForShutdown: () => invalidate("watcher_shutdown"),
    status: () =>
      Object.freeze({
        observationDigest: observation?.observationDigest ?? null,
        target,
      }),
  });
};
