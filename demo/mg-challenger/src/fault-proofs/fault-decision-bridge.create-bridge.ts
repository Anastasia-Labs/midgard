import type { WorkflowActuationPermitController } from "@al-ft/midgard-fault-proofs/workflow/actuation-permit";
import type { HeaderDecision } from "@al-ft/midgard-fault-proofs/workflow/header-classifier";
import { watcherSameCanonicalJson } from "@al-ft/midgard-replica/canonical-json";
import {
  type WatcherAuthenticatedStateQueueObservation,
  type WatcherStateQueueHeaderObservation,
} from "@al-ft/midgard-replica/state-queue";

import { classificationMissRecorder } from "./fault-decision-bridge.classification-miss.js";
import { classificationPass } from "./fault-decision-bridge.classification-pass.js";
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
  MAXIMUM_CLASSIFICATION_CONCURRENCY,
  observationPreservesTarget,
  preservesObservationAuthority,
  selectedTarget,
  unclassifiedTargetIndex,
  WATCHER_FAULT_DECISION_BRIDGE_SCHEMA_VERSION,
  type WatcherFaultDecisionBridge,
  type WatcherFaultDecisionBridgeResult,
  WatcherFaultDecisionRetired,
  type WatcherFaultDecisionTarget,
} from "./fault-decision-bridge.selected-target.js";
import { type WatcherFaultProofDeadline } from "./fault-proof-supervisor.validate-job.js";

export const createBridge = (input: {
  readonly application: BridgeApplication;
  readonly maximumClassificationConcurrency: number;
  readonly dependencies: BridgeDependencies;
}): WatcherFaultDecisionBridge => {
  if (
    !Number.isSafeInteger(input.maximumClassificationConcurrency) ||
    input.maximumClassificationConcurrency < 1 ||
    input.maximumClassificationConcurrency > MAXIMUM_CLASSIFICATION_CONCURRENCY
  ) {
    throw new Error(
      "fault decision bridge classification concurrency is out of bounds",
    );
  }
  const hubOraclePolicyId = input.application.hubOraclePolicyId;
  let classificationEpoch = 0;
  let rollbackGeneration = 0;
  let observation: WatcherAuthenticatedStateQueueObservation | null = null;
  let target: WatcherFaultDecisionTarget | null = null;
  let targetDecision: HeaderDecision | null = null;
  let targetDeadline: WatcherFaultProofDeadline | null = null;
  let actuationController: WorkflowActuationPermitController | null = null;
  let preparedResult: WatcherFaultDecisionBridgeResult | null = null;
  let serial: Promise<void> = Promise.resolve();
  type ClassificationBinding = Readonly<{
    predecessor: WatcherStateQueueHeaderObservation | undefined;
    deadline: WatcherFaultProofDeadline;
  }>;
  let verified: ReturnType<typeof classificationPass>["verified"] | undefined;
  let targetClassification: ClassificationBinding | null = null;
  const misses = classificationMissRecorder(input.dependencies);
  const skippedRecorder = skippedHeadersRecorder(input.dependencies, misses);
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
    preparedResult = null;
    targetClassification = null;
    verified = undefined;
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
      preparedResult = null;
    }
    const previous = observation;
    const continuous =
      previous !== null && preservesObservationAuthority(previous, candidate);
    const pass = classificationPass(
      input,
      candidate,
      target,
      continuous ? verified : undefined,
    );
    verified = undefined;
    const sameQueueEvidence =
      target !== null &&
      continuous &&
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
    let retainedPendingDecision: HeaderDecision | null = null;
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
    const classifications = new Array<HeaderDecision | null>(
      candidate.finalizedHeaders.length,
    );
    let nextHeaderIndex = 0;
    let deferredFromIndex = candidate.finalizedHeaders.length;
    let failedIndex = candidate.finalizedHeaders.length;
    let headerFailure: unknown;
    let classificationFailed = false;
    let classificationFailure: unknown;
    const keepPending = (index: number) => {
      const header = candidate.finalizedHeaders[index]!;
      try {
        if (
          observation !== null &&
          target !== null &&
          targetDecision?.decision === "fault_detected" &&
          actuationController !== null &&
          targetDeadline !== null &&
          target.headerHash === header.headerHash &&
          watcherSameCanonicalJson(
            targetDeadline,
            input.dependencies.deadlineForHeader(header),
          ) &&
          preservesPendingTargetEvidence(observation, candidate, target)
        ) {
          assertRetainedTargetAuthority();
          classifications[index] = targetDecision;
          retainedPendingDecision = targetDecision;
        } else classifications[index] = null;
      } catch (error) {
        classificationFailed = true;
        classificationFailure = error;
      }
    };
    const classifyNext = async (): Promise<void> => {
      while (!classificationFailed) {
        if (pass.shouldYield(nextHeaderIndex, deferredFromIndex)) return;
        const index = nextHeaderIndex;
        nextHeaderIndex += 1;
        if (index >= deferredFromIndex) return;
        const header = candidate.finalizedHeaders[index]!;
        const { headerHash } = header;
        if (skipped.has(headerHash) || misses.skippedPastHorizon(headerHash)) {
          classifications[index] = null;
          continue;
        }
        const availability = pendingAvailability?.get(headerHash);
        if (availability === "pending") {
          keepPending(index);
          continue;
        }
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
            candidate,
            index,
            admitted.header.prevHeaderHash,
          );
          if (token !== classificationEpoch) {
            throw new WatcherFaultDecisionRetired(
              "state-queue authority changed before fault classification",
            );
          }
          const deadline = input.dependencies.deadlineForHeader(header);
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
            watcherSameCanonicalJson(targetClassification.deadline, deadline) &&
            watcherSameCanonicalJson(targetDeadline, deadline)
          ) {
            assertRetainedTargetAuthority();
            classifications[index] = targetDecision;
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
            deadline,
            availability === "open_expired",
          );
          if (token !== classificationEpoch) {
            throw new WatcherFaultDecisionRetired(
              "state-queue authority changed during fault classification",
            );
          }
          if (decision === null) {
            verification.record(authenticatedObservationDigest, "pending_da");
            keepPending(index);
            continue;
          }
          classifications[index] = decision;
          if (pass.reused(decision)) continue;
          verification.recordDecision(authenticatedObservationDigest, decision);
          skippedRecorder.decided(headerHash, decision);
          if (decision.decision === "fault_detected")
            classifiedBindings.set(headerHash, { predecessor, deadline });
          misses.classified(headerHash);
        } catch (error) {
          const miss = misses.resolve({
            error,
            observation: candidate,
            index,
            merged,
            verification,
            subjectDigest: verificationSubjectDigest,
          });
          if (
            miss.outcome === "fail" &&
            error instanceof WatcherFaultDecisionRetired
          ) {
            classificationFailed = true;
            classificationFailure = miss.failure;
            return;
          }
          // Classification reads only a header and its predecessors, so a
          // failure, like a deferral, keeps the classified prefix and retries
          // this header and the rest on a later pass, which then reports the
          // failure. A skip goes on with the next header.
          if (miss.outcome === "fail" && index < failedIndex) {
            failedIndex = index;
            headerFailure = miss.failure;
          }
          if (miss.outcome !== "skip")
            deferredFromIndex = Math.min(deferredFromIndex, index);
          classifications[index] = null;
        }
      }
    };
    await Promise.all(
      Array.from(
        {
          length: Math.min(
            input.maximumClassificationConcurrency,
            candidate.finalizedHeaders.length,
          ),
        },
        async () => await classifyNext(),
      ),
    );
    if (classificationFailed) throw classificationFailure;
    if (unclassifiedTargetIndex(candidate, target, failedIndex) >= 0)
      throw headerFailure;
    const more = nextHeaderIndex < deferredFromIndex;
    if (more) deferredFromIndex = nextHeaderIndex;
    classifications.fill(null, deferredFromIndex);
    const held = unclassifiedTargetIndex(candidate, target, deferredFromIndex);
    if (held >= 0) {
      assertRetainedTargetAuthority();
      classifications[held] = reusedTargetDecision = targetDecision;
    }
    await holds.settle(candidate, classifications);
    const decisions: HeaderDecision[] = [];
    for (let index = 0; index < classifications.length; index += 1) {
      const classification = classifications[index];
      if (classification === undefined)
        throw new Error("bounded production classification omitted a header");
      if (classification !== null) decisions.push(classification);
    }
    for (const decision of decisions) {
      if (decision.decision === "fault_detected")
        await input.dependencies.append(decision);
    }
    // Classification may finish out of order, but append and CorrectionLock
    // target selection remain in exact finalized queue order.
    if (token !== classificationEpoch) {
      throw new WatcherFaultDecisionRetired(
        "state-queue authority changed during decision append",
      );
    }
    input.dependencies.assertObservation(candidate);
    if (retainedPendingDecision !== null || reusedTargetDecision !== null)
      assertRetainedTargetAuthority();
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
      ((retainedPendingDecision !== null &&
        selectedDecision === retainedPendingDecision) ||
        (reusedTargetDecision !== null &&
          selectedDecision === reusedTargetDecision))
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
    verified = pass.verified;
    observation = candidate;
    target = selected;
    targetDecision = selectedDecision;
    targetDeadline = selectedDeadline;
    targetClassification =
      allAvailable && selected !== null
        ? (classifiedBindings.get(selected.headerHash) ?? null)
        : null;
    preparedResult = Object.freeze({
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
    return {
      prepared: preparedResult,
      failed:
        failedIndex < candidate.finalizedHeaders.length
          ? { failure: headerFailure }
          : null,
    };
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
