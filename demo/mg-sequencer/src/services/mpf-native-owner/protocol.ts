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
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NATIVE_MPF_REPLAY_SCHEMA,
  type NativeMpfApplyResult,
  type NativeMpfCanonicalRootRecovery,
  type NativeMpfGenerationHandle,
  type NativeMpfOwnerClient,
  type NativeMpfOwnerDiagnostics,
  NativeMpfRestoreReadFailed,
  NativeMpfRootNotRetained,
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
