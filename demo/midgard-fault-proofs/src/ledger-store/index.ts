/**
 * Immutable UTxO ledgers addressed by MPF root. Memory and SQLite stores use
 * the TypeScript engine. The native KV store delegates to the Rust owner.
 */
export { EMPTY_LEDGER_ROOT } from "./engine.js";
export {
  LedgerEntryNotCanonical,
  type LedgerMutationRefusalReason,
  LedgerMutationRefused,
  LedgerNodeMissing,
  LedgerNotRetained,
  LedgerOutputMissing,
  LedgerSnapshotRefused,
  LedgerWitnessRefused,
} from "./errors.js";
export type {
  Ledger,
  LedgerApplyEngine,
  LedgerMutation,
  LedgerRead,
  LedgerSource,
  LedgerStoreOptions,
} from "./ledger.js";
export { createMemoryLedgerStorage } from "./memory.js";
export { ledgerAt, ledgerProof, ledgerReads, ledgerTrie } from "./read.js";
export { createRetainedReplay } from "./retained-replay.js";
export type {
  LedgerStorage,
  LedgerStorageChange,
  LedgerStorageCounts,
  NodeHash,
  OutRefHex,
  StoredBranch,
  StoredLeaf,
  StoredNode,
} from "./storage.js";
export {
  createLedgerStore,
  type LedgerAdoption,
  type LedgerPersistOptions,
  type LedgerStore,
} from "./store.js";
export {
  ledgerFromWitness,
  type LedgerWitness,
  recordWitness,
  type WitnessBranch,
  type WitnessNode,
} from "./witness.js";
