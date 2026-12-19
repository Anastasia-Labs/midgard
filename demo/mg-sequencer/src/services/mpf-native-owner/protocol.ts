import type { MessagePort } from "node:worker_threads";

import type { Ledger } from "@al-ft/midgard-fault-proofs/ledger-store";
import type {
  NativeMpfCanonicalRootRecovery,
  NativeMpfGenerationHandle,
  NativeMpfOwnerClient,
  NativeMpfOwnerDiagnostics,
  PersistedNativeMpfReplay,
} from "@al-ft/midgard-mpf-native";

export {
  assertNativeMpfGenerationHandle,
  assertNativeMpfHashHex,
  assertNativeMpfOpaqueId,
  NATIVE_MPF_APPLY_MAX_NODE_ROUNDS,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NATIVE_MPF_OWNER_NODE_CACHE_BYTES,
  NATIVE_MPF_REPLAY_SCHEMA,
  NATIVE_MPF_RPC_DIGEST_DOMAIN,
  NATIVE_MPF_RPC_MAGIC,
  NATIVE_MPF_RPC_SCHEMA,
  type NativeMpfApplyResult,
  type NativeMpfCanonicalRootRecovery,
  NativeMpfClosureIncomplete,
  type NativeMpfGenerationHandle,
  type NativeMpfOwnerClient,
  type NativeMpfOwnerDiagnostics,
  NativeMpfRestoreReadFailed,
  NativeMpfRootNotRetained,
  type NativeMpfRpcFrame,
  NativeMpfRpcKind,
  type PersistedNativeMpfReplay,
} from "@al-ft/midgard-mpf-native";

export type ReplayDelta = Readonly<{ digest: string; produced: number }>;

export interface NativeMpfOwnerService extends NativeMpfOwnerClient {
  createWorkerPort(): MessagePort;
  promote(
    handle: NativeMpfGenerationHandle,
    blockCount?: number,
  ): Promise<void>;
  recover(replay: PersistedNativeMpfReplay): Promise<void>;
  restoreCanonicalRoot(plan: NativeMpfCanonicalRootRecovery): Promise<void>;
  retain(
    roots: ReadonlySet<string>,
    expectedDurableRoot: string,
  ): Promise<{ readonly notRetained: ReadonlySet<string> }>;
  ledger(root: string): Promise<Ledger>;
  persistLedger(ledger: Ledger, replay?: ReplayDelta): Promise<void>;
  promoteRetained?(digest: string): Promise<boolean>;
  currentDurableRoot(): string;
  diagnostics(): Promise<NativeMpfOwnerDiagnostics>;
  terminalFailure(): Error | undefined;
  close(): Promise<void>;
}
