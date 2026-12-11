import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import type {
  AdvanceWatermarkResult,
  MempoolDiagnostics,
  OpenSummary,
  PruneWalResult,
  WalRangeResult,
} from "./types.js";

export interface NativeOpenConfig {
  readonly walDir: string;
  readonly segmentMaxBytes?: bigint;
  readonly groupCommitWindowUs?: number;
  readonly groupCommitMaxBytes?: number;
  readonly groupCommitMaxRecords?: number;
  readonly syncMode?: string;
  readonly requireBaseUtxos?: boolean;
  readonly weightPerByte?: bigint;
  readonly memUnitsPerWeight?: bigint;
  readonly stepsPerWeight?: bigint;
}

export interface NativeSelectionOptions {
  readonly order?: string;
  readonly maxTxs?: number;
  readonly maxBytes?: bigint;
  readonly maxExUnitsMem?: bigint;
  readonly maxExUnitsSteps?: bigint;
  readonly includeUndurable?: boolean;
  readonly includeCbor?: boolean;
}

export interface NativeOpenResult extends OpenSummary {
  readonly handle: number;
}

export interface NativeMempoolAddon {
  readonly nativeSelfTest: () => string;
  readonly open: (
    config: NativeOpenConfig,
    baseUtxosPacked?: Uint8Array,
  ) => NativeOpenResult;
  readonly admitBatchAsync: (
    handle: number,
    batchPacked: Uint8Array,
  ) => Promise<Buffer>;
  readonly advanceWatermarkAsync: (
    handle: number,
    walEndSeq: bigint,
    headerHash: Uint8Array,
  ) => Promise<AdvanceWatermarkResult>;
  readonly reconcileForeignBlock: (
    handle: number,
    payloadPacked: Uint8Array,
  ) => Buffer;
  readonly peekCausalBatch: (
    handle: number,
    options?: NativeSelectionOptions,
  ) => Buffer;
  readonly drainOrdered: (
    handle: number,
    options?: NativeSelectionOptions,
  ) => Buffer;
  readonly readWalRange: (
    handle: number,
    afterSeq: bigint,
    maxBytes: number,
    maxRecords: number,
  ) => WalRangeResult;
  readonly pruneWalThrough: (
    handle: number,
    throughSeq: bigint,
  ) => PruneWalResult;
  readonly evictLowestFee: (
    handle: number,
    maxTxCount: number,
    targetFreeBytes?: bigint,
  ) => Buffer;
  readonly seedBaseUtxos: (handle: number, utxosPacked: Uint8Array) => number;
  readonly applyBaseDelta: (
    handle: number,
    spentPacked: Uint8Array,
    producedPacked: Uint8Array,
  ) => void;
  readonly hasTx: (handle: number, txId: Uint8Array) => boolean;
  readonly getLiveUtxo: (handle: number, outref: Uint8Array) => Buffer | null;
  readonly diagnostics: (handle: number) => MempoolDiagnostics;
  readonly close: (handle: number) => void;
}

let cachedAddon: NativeMempoolAddon | undefined;

const moduleLocation = (): { readonly dir: string; readonly file: string } => {
  const file = fileURLToPath(import.meta.url);
  return { dir: dirname(file), file };
};

export const defaultNativeMempoolAddonCandidates = (): readonly string[] => {
  const { dir } = moduleLocation();
  return [
    resolve(dir, "../native/target/release/midgard-mempool-native.node"),
    "/app/native/midgard-mempool-native.node",
  ];
};

const verifyNativeAddon = (
  addonPath: string,
  loaded: Record<string, unknown>,
): NativeMempoolAddon => {
  const required = [
    "nativeSelfTest",
    "open",
    "admitBatchAsync",
    "advanceWatermarkAsync",
    "reconcileForeignBlock",
    "peekCausalBatch",
    "drainOrdered",
    "readWalRange",
    "pruneWalThrough",
    "evictLowestFee",
    "seedBaseUtxos",
    "applyBaseDelta",
    "hasTx",
    "getLiveUtxo",
    "diagnostics",
    "close",
  ];
  for (const name of required) {
    if (typeof loaded[name] !== "function") {
      throw new Error(
        `Native mempool addon at ${addonPath} is missing export "${name}"`,
      );
    }
  }
  const addon = loaded as unknown as NativeMempoolAddon;
  const selfTest = JSON.parse(addon.nativeSelfTest()) as {
    readonly status?: unknown;
  };
  if (selfTest.status !== "pass") {
    throw new Error(
      `Native mempool addon self-test failed at ${addonPath}: ${JSON.stringify(selfTest)}`,
    );
  }
  return addon;
};

export const loadNativeMempoolAddon = (
  explicitPath?: string,
): NativeMempoolAddon => {
  const envPath =
    explicitPath ?? process.env.MIDGARD_MEMPOOL_NATIVE_PATH?.trim();
  const { file } = moduleLocation();
  const require = createRequire(file);

  if (envPath && envPath.length > 0) {
    if (!existsSync(envPath)) {
      throw new Error(`Native mempool addon not found at ${envPath}`);
    }
    const loaded = require(envPath) as Record<string, unknown>;
    return verifyNativeAddon(envPath, loaded);
  }

  if (cachedAddon !== undefined) return cachedAddon;

  for (const candidate of defaultNativeMempoolAddonCandidates()) {
    if (existsSync(candidate)) {
      const loaded = require(candidate) as Record<string, unknown>;
      cachedAddon = verifyNativeAddon(candidate, loaded);
      return cachedAddon;
    }
  }

  throw new Error(
    `Compiled midgard-mempool-native.node addon not found. Run "pnpm --dir demo/midgard-mempool-native run native:build".`,
  );
};
