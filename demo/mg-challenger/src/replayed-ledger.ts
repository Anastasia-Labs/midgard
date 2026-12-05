export {
  createWatcherReplayedLedger,
  isWatcherReplaySourcePending,
  watcherReplayAvailabilityAuthority,
} from "./fault-proofs/replayed-ledger.js";
export {
  readWatcherUserEventScriptBinding,
  verifyWatcherUserEventScriptBinding,
} from "./runtime/deployment-identity.verify-watcher-user-event-script-binding.js";
export {
  createFollowerRawReads,
  createWatcherFollowerReplaySource,
  createWatcherFollowerUserEvents,
  createWatcherProofRetention,
  createWatcherProofRosterRetention,
  createWatcherReplayRetention,
  readWatcherObservation,
  type WatcherObservationAuthority,
  watcherProjection,
  type WatcherProjectionDeployment,
  watcherUnitHistoryPolicies,
} from "@al-ft/midgard-replica/l1-follower";
