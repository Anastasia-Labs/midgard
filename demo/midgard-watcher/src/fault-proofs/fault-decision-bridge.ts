import "./fault-proof-supervisor.js";
export {
  createWatcherFaultDecisionBridge,
  unsafeCreateWatcherFaultDecisionBridgeForTest,
} from "./fault-decision-bridge.create-watcher-fault-decision-bridge.js";
export {
  WATCHER_FAULT_DECISION_BRIDGE_SCHEMA_VERSION,
  type WatcherFaultDecisionBridge,
  type WatcherFaultDecisionBridgeResult,
  WatcherFaultDecisionRetired,
  type WatcherFaultDecisionTarget,
} from "./fault-decision-bridge.selected-target.js";
