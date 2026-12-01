export { unsafeCorrectionLockWitnessForTest } from "./authenticated-state-queue-observation.correction-lock-witness.js";
export {
  assertWatcherStateQueueHeaderObservation,
  assertWatcherStateQueueObservation,
  RELEASE_FINALITY_DEPTH,
  WATCHER_AUTHENTICATED_STATE_QUEUE_OBSERVATION_SCHEMA_VERSION,
  WATCHER_STATE_QUEUE_REMOVAL_KINDS,
  type WatcherAuthenticatedStateQueueObservation,
  type WatcherCorrectionLockObservation,
  type WatcherMergedHeaderProof,
  type WatcherReleasedHeaderProof,
  type WatcherRemovedHeaderProof,
  type WatcherStateQueueHeaderObservation,
  type WatcherStateQueueRemovalKind,
} from "./authenticated-state-queue-observation.parse-persisted-header.js";
export { WatcherRetainedHeaderAttestationPendingError } from "./authenticated-state-queue-observation.parse-persisted-header.js";
export { unsafeAdmitWatcherStateQueueObservationForReplayTest } from "./authenticated-state-queue-observation.parse-persisted-observation.js";
