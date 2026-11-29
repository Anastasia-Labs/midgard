export {
  openWatcherFaultDecisionJournal,
  readWatcherFaultDecisionEvidence,
  unsafeOpenWatcherFaultDecisionJournalForTest,
  validateWatcherFaultDecisionJournalConfiguration,
} from "./fault-decision-journal.create-journal.js";
export {
  type UnsafeWatcherFaultDecisionJournalForTest,
  WATCHER_FAULT_DECISION_JOURNAL_SCHEMA_VERSION,
  WATCHER_FAULT_DECISION_RECORD_SCHEMA_VERSION,
  type WatcherFaultDecisionJournal,
  type WatcherPersistedFaultDecisionRecord,
} from "./fault-decision-journal.exact-record.js";
