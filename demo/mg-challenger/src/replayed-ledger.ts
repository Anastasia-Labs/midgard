/** Supported replay host for the watcher and native watcher journeys. */
export {
  createWatcherReplayedLedger,
  isWatcherReplaySourcePending,
  watcherReplayAvailabilityAuthority,
  type WatcherReplayedLedger,
} from "./fault-proofs/replayed-ledger.js";
export {
  readWatcherUserEventScriptBinding,
  verifyWatcherUserEventScriptBinding,
} from "./runtime/deployment-identity.verify-watcher-user-event-script-binding.js";
export {
  watcherFollowerProjections,
  watcherRetainedDepth,
} from "@al-ft/midgard-replica/l1-follower";
export {
  readWatcherObservation,
  type WatcherObservationAuthority,
} from "@al-ft/midgard-replica/l1-follower";
export {
  watcherProjection,
  type WatcherProjectionDeployment,
  watcherUnitHistoryPolicies,
} from "@al-ft/midgard-replica/l1-follower";
export {
  createWatcherProofRetention,
  createWatcherProofRosterRetention,
  type WatcherProofRetention,
} from "@al-ft/midgard-replica/l1-follower";
export { createFollowerRawReads } from "@al-ft/midgard-replica/l1-follower";
export {
  createWatcherReplayRetention,
  type WatcherReplayRetention,
} from "@al-ft/midgard-replica/l1-follower";
export {
  createWatcherFollowerReplaySource,
  type WatcherFollowerReplaySource,
} from "@al-ft/midgard-replica/l1-follower";
export {
  createWatcherFollowerUserEvents,
  type WatcherUserEventIdentity,
  type WatcherUserEventScripts,
} from "@al-ft/midgard-replica/l1-follower";
