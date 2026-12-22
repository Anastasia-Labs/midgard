import type { ReplicaScriptVerificationMode } from "@al-ft/midgard-replica";

import type { MgNodeConfigFile } from "./manifest-config.js";
import type { SyncOutcome } from "./sync-health.js";

/** Initial configuration passed via `workerData` to the dedicated `mg-node` sync worker. */
export type SyncWorkerInitPayload = Readonly<{
  cfg: MgNodeConfigFile;
  dataDir: string;
  verifyScripts: ReplicaScriptVerificationMode;
  indexHistory: boolean;
  archive: boolean;
  p2pListen: readonly string[];
  syncIntervalMs: number;
  softFeedEnabled?: boolean;
}>;

/** Snapshot of follower-backed metadata pushed from the sync worker to the HTTP thread. */
export type SyncFollowerSnapshot = Readonly<{
  currentSlot: number;
  ready: boolean;
  reasons: readonly string[];
  activeOperatorKey?: string;
}>;

/** Messages sent from the HTTP main thread to the sync worker. */
export type MainToSyncWorkerMessage =
  | Readonly<{
      type: "readHistoricalLedger";
      id: number;
      utxosRoot: string;
      outRefsHex: readonly string[];
    }>
  | Readonly<{ type: "syncNow"; id: number }>
  | Readonly<{ type: "shutdown"; id: number }>;

/** Messages sent from the sync worker to the HTTP main thread. */
export type SyncWorkerToMainMessage =
  | Readonly<{
      type: "ready";
      peerId?: string;
      multiaddrs: readonly string[];
      followerState: SyncFollowerSnapshot;
    }>
  | Readonly<{ type: "startupError"; message: string }>
  | Readonly<{
      type: "projectionChanged";
      kind: "bootstrap" | "blockApplied" | "rollback" | "headLevels";
      headerHash?: string;
      prevHeaderHash?: string;
      txIds?: readonly string[];
      spent?: readonly string[];
      producedOutRefs?: readonly string[];
    }>
  | Readonly<{ type: "followerState"; snapshot: SyncFollowerSnapshot }>
  | Readonly<{ type: "syncOutcome"; outcome: SyncOutcome }>
  | Readonly<{ type: "syncError"; message: string }>
  | Readonly<{ type: "rpcResult"; id: number; ok: true; value: unknown }>
  | Readonly<{
      type: "rpcResult";
      id: number;
      ok: false;
      message: string;
      notRetained?: boolean;
    }>;
