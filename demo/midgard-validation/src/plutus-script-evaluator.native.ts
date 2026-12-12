import type * as NodeFs from "node:fs";
import type * as NodeModule from "node:module";
import type * as NodeOs from "node:os";
import type * as NodePath from "node:path";
import type * as NodeUrl from "node:url";

import { MIDGARD_PLUTUS_PROTOCOL_MAJOR_VERSION } from "./cek-builtin.pinned-evaluator.js";
import { MidgardUplcCapabilityError } from "./plutus-script-evaluator.capability-error.js";
import type {
  MidgardUplcEvalProgram,
  MidgardUplcEvalProgramAsync,
  MidgardUplcEvalTxRedeemersAsync,
} from "./plutus-script-evaluator.js";

type NodeHostBuiltins = {
  readonly fs: typeof NodeFs;
  readonly module: typeof NodeModule;
  readonly os: typeof NodeOs;
  readonly path: typeof NodePath;
  readonly url: typeof NodeUrl;
};

let cachedHostBuiltins: NodeHostBuiltins | null | undefined;
const nodeHostBuiltins = (): NodeHostBuiltins | undefined => {
  if (cachedHostBuiltins !== undefined) return cachedHostBuiltins ?? undefined;
  const getter =
    typeof process === "object" &&
    process !== null &&
    typeof process.getBuiltinModule === "function"
      ? process.getBuiltinModule.bind(process)
      : undefined;
  if (getter === undefined) {
    cachedHostBuiltins = null;
    return undefined;
  }
  // Use dynamic specifier construction so browser bundlers do not treat the
  // optional Node host probe as a static `node:*` import.
  const load = <T>(name: string): T | undefined =>
    getter(`node:${name}`) as T | undefined;
  const fs = load<typeof NodeFs>("fs");
  const mod = load<typeof NodeModule>("module");
  const os = load<typeof NodeOs>("os");
  const path = load<typeof NodePath>("path");
  const url = load<typeof NodeUrl>("url");
  if (!fs || !mod || !os || !path || !url) {
    cachedHostBuiltins = null;
    return undefined;
  }
  cachedHostBuiltins = { fs, module: mod, os, path, url };
  return cachedHostBuiltins;
};

/**
 * Exact `uplc_build_info().semanticsDigest` of the owner-approved PV11
 * `@lucid-evolution/uplc@0.5.3` evaluator (`colll78/aiken@2b206fb3`).
 */
export const PINNED_UPLC_SEMANTICS_DIGEST =
  "4bb8c1b89842447eeeec7886667322a0b673ee21dedebe43ab686688bc9aaecf";

export type NativeValidationAddon = {
  readonly nativeValidationInfo: () => string;
  readonly verifyEd25519Native: (
    vkey: Uint8Array,
    message: Uint8Array,
    signature: Uint8Array,
  ) => boolean;
  readonly extractBatchOutRefs: (packedTxs: Uint8Array) => Buffer;
  readonly extractBatchOutRefsAsync: (packedTxs: Uint8Array) => Promise<Buffer>;
  readonly checkBatchStateless: (
    packedTxs: Uint8Array,
    params: {
      readonly expectedNetworkId: number;
      readonly minFeeA: bigint;
      readonly minFeeB: bigint;
      readonly skipConsensusCheck?: boolean;
      readonly includeOutrefs?: boolean;
    },
  ) => Buffer;
  readonly checkBatchStatelessAsync: (
    packedTxs: Uint8Array,
    params: {
      readonly expectedNetworkId: number;
      readonly minFeeA: bigint;
      readonly minFeeB: bigint;
      readonly skipConsensusCheck?: boolean;
      readonly includeOutrefs?: boolean;
    },
  ) => Promise<Buffer>;
  readonly validateBatchStateful: (
    packedTxs: Uint8Array,
    utxoSnapshot: Uint8Array,
    params: {
      readonly expectedNetworkId: number;
      readonly minFeeA: bigint;
      readonly minFeeB: bigint;
      readonly nowCardanoSlotNo: bigint;
      readonly zeroTime: bigint;
      readonly zeroSlot: bigint;
      readonly slotLength: bigint;
      readonly coinsPerUtxoByte?: bigint;
      readonly enforceScriptBudget?: boolean;
      readonly skipConsensusCheck?: boolean;
      readonly includeDeltas?: boolean;
    },
  ) => Buffer;
  readonly validateBatchStatefulAsync: (
    packedTxs: Uint8Array,
    utxoSnapshot: Uint8Array,
    params: {
      readonly expectedNetworkId: number;
      readonly minFeeA: bigint;
      readonly minFeeB: bigint;
      readonly nowCardanoSlotNo: bigint;
      readonly zeroTime: bigint;
      readonly zeroSlot: bigint;
      readonly slotLength: bigint;
      readonly coinsPerUtxoByte?: bigint;
      readonly enforceScriptBudget?: boolean;
      readonly skipConsensusCheck?: boolean;
      readonly includeDeltas?: boolean;
    },
  ) => Promise<Buffer>;
  readonly replayBlockNative: (
    orderedEvents: Uint8Array,
    preStateUtxos: Uint8Array,
    params: {
      readonly expectedNetworkId: number;
      readonly minFeeA: bigint;
      readonly minFeeB: bigint;
      readonly nowCardanoSlotNo: bigint;
      readonly zeroTime: bigint;
      readonly zeroSlot: bigint;
      readonly slotLength: bigint;
      readonly coinsPerUtxoByte?: bigint;
      readonly enforceScriptBudget?: boolean;
      readonly skipConsensusCheck?: boolean;
      readonly includeNetDeltas?: boolean;
      readonly includeStepDeltas?: boolean;
      readonly failFastOnNormalReject?: boolean;
    },
  ) => Buffer;
  readonly prepareCommittedNormalImportAsync?: NativeValidationAddon["replayBlockNativeAsync"];
  readonly replayBlockNativeAsync: (
    orderedEvents: Uint8Array,
    preStateUtxos: Uint8Array,
    params: {
      readonly expectedNetworkId: number;
      readonly minFeeA: bigint;
      readonly minFeeB: bigint;
      readonly nowCardanoSlotNo: bigint;
      readonly zeroTime: bigint;
      readonly zeroSlot: bigint;
      readonly slotLength: bigint;
      readonly coinsPerUtxoByte?: bigint;
      readonly enforceScriptBudget?: boolean;
      readonly skipConsensusCheck?: boolean;
      readonly includeNetDeltas?: boolean;
      readonly includeStepDeltas?: boolean;
      readonly failFastOnNormalReject?: boolean;
    },
  ) => Promise<Buffer>;
};

type NativeUplcAddon = {
  readonly eval_program_raw?: unknown;
  readonly eval_program_raw_async?: unknown;
  readonly eval_tx_redeemers_async?: unknown;
  readonly uplc_build_info?: unknown;
  readonly nativeValidationInfo?: unknown;
  readonly verifyEd25519Native?: unknown;
  readonly extractBatchOutRefs?: unknown;
  readonly extractBatchOutRefsAsync?: unknown;
  readonly checkBatchStateless?: unknown;
  readonly checkBatchStatelessAsync?: unknown;
  readonly validateBatchStateful?: unknown;
  readonly validateBatchStatefulAsync?: unknown;
  readonly replayBlockNative?: unknown;
  readonly replayBlockNativeAsync?: unknown;
};

type VerifiedNativeUplcAddon = {
  readonly sync: MidgardUplcEvalProgram;
  readonly async: MidgardUplcEvalProgramAsync;
  readonly batchAsync: MidgardUplcEvalTxRedeemersAsync;
  readonly batchValidator?: NativeValidationAddon;
};

type UplcBuildInfo = {
  readonly protocolMajorVersion?: unknown;
  readonly costModelLengths?: { readonly PlutusV3?: unknown };
  readonly semanticsDigest?: unknown;
  readonly selfTest?: unknown;
};

const loadedByPath = new Map<string, VerifiedNativeUplcAddon>();
const UNLOADED = Symbol("unloaded");
let cachedDefaultAddon: VerifiedNativeUplcAddon | undefined | typeof UNLOADED =
  UNLOADED;

// Supports both ESM (`import.meta.url`) and CJS (`__filename` from tsup `--format cjs`).
const moduleLocation = (
  host: NodeHostBuiltins,
): {
  readonly dir: string;
  readonly requireBase: string;
} => {
  if (typeof __filename === "string") {
    return { dir: host.path.dirname(__filename), requireBase: __filename };
  }
  const filePath = host.url.fileURLToPath(import.meta.url);
  return { dir: host.path.dirname(filePath), requireBase: filePath };
};

const defaultAddonCandidates = (host: NodeHostBuiltins): readonly string[] => [
  host.path.resolve(
    moduleLocation(host).dir,
    "../native/uplc-evaluator/target/release/midgard-uplc-evaluator.node",
  ),
  "/app/native/midgard-uplc-evaluator.node",
];

const verifyAddon = (
  addonPath: string,
  addon: NativeUplcAddon,
): VerifiedNativeUplcAddon => {
  if (
    typeof addon.eval_program_raw !== "function" ||
    typeof addon.eval_program_raw_async !== "function" ||
    typeof addon.eval_tx_redeemers_async !== "function" ||
    typeof addon.uplc_build_info !== "function"
  ) {
    throw new MidgardUplcCapabilityError(
      `Native UPLC addon at ${addonPath} lacks eval_program_raw, eval_program_raw_async, eval_tx_redeemers_async or uplc_build_info`,
    );
  }
  const rawInfo = (addon.uplc_build_info as () => unknown)();
  if (typeof rawInfo !== "string") {
    throw new MidgardUplcCapabilityError(
      `Native UPLC addon at ${addonPath} returned non-string build info`,
    );
  }
  const info = JSON.parse(rawInfo) as UplcBuildInfo;
  if (
    info.selfTest !== "pass" ||
    info.protocolMajorVersion !== MIDGARD_PLUTUS_PROTOCOL_MAJOR_VERSION ||
    info.costModelLengths?.PlutusV3 !== 350 ||
    info.semanticsDigest !== PINNED_UPLC_SEMANTICS_DIGEST
  ) {
    throw new MidgardUplcCapabilityError(
      `Native UPLC addon at ${addonPath} failed PV11 semantics verification (digest=${String(info.semanticsDigest)}, selfTest=${JSON.stringify(info.selfTest)})`,
    );
  }
  const hasBatchValidator =
    typeof addon.nativeValidationInfo === "function" &&
    typeof addon.verifyEd25519Native === "function" &&
    typeof addon.extractBatchOutRefs === "function" &&
    typeof addon.extractBatchOutRefsAsync === "function" &&
    typeof addon.checkBatchStateless === "function" &&
    typeof addon.checkBatchStatelessAsync === "function" &&
    typeof addon.validateBatchStateful === "function" &&
    typeof addon.validateBatchStatefulAsync === "function" &&
    typeof addon.replayBlockNative === "function" &&
    typeof addon.replayBlockNativeAsync === "function";
  return {
    sync: addon.eval_program_raw as MidgardUplcEvalProgram,
    async: addon.eval_program_raw_async as MidgardUplcEvalProgramAsync,
    batchAsync:
      addon.eval_tx_redeemers_async as MidgardUplcEvalTxRedeemersAsync,
    batchValidator: hasBatchValidator
      ? (addon as unknown as NativeValidationAddon)
      : undefined,
  };
};

const loadAddonAt = (
  host: NodeHostBuiltins,
  addonPath: string,
): VerifiedNativeUplcAddon => {
  const cached = loadedByPath.get(addonPath);
  if (cached !== undefined) return cached;
  let loaded: unknown;
  try {
    const require = host.module.createRequire(moduleLocation(host).requireBase);
    loaded = require(addonPath);
  } catch (cause) {
    throw new MidgardUplcCapabilityError(
      `Failed to load native UPLC addon at ${addonPath}`,
      { cause },
    );
  }
  if (loaded === null || typeof loaded !== "object") {
    throw new MidgardUplcCapabilityError(
      `Native UPLC addon at ${addonPath} exported no object`,
    );
  }
  const evaluator = verifyAddon(addonPath, loaded as NativeUplcAddon);
  loadedByPath.set(addonPath, evaluator);
  return evaluator;
};

const tryLoadVerifiedNativeAddon = (): VerifiedNativeUplcAddon | undefined => {
  const host = nodeHostBuiltins();
  if (host === undefined) return undefined;
  const explicitPath = process.env.MIDGARD_UPLC_NATIVE_PATH?.trim();
  if (explicitPath !== undefined && explicitPath.length > 0) {
    if (!host.fs.existsSync(explicitPath)) {
      throw new MidgardUplcCapabilityError(
        `MIDGARD_UPLC_NATIVE_PATH does not exist: ${explicitPath}`,
      );
    }
    return loadAddonAt(host, explicitPath);
  }
  if (cachedDefaultAddon !== UNLOADED) return cachedDefaultAddon;
  for (const candidate of defaultAddonCandidates(host)) {
    if (host.fs.existsSync(candidate)) {
      cachedDefaultAddon = loadAddonAt(host, candidate);
      return cachedDefaultAddon;
    }
  }
  cachedDefaultAddon = undefined;
  return undefined;
};

/**
 * Loads the verified native Rust N-API evaluator if present, or returns
 * `undefined` when no native binary is installed on this host. A present binary
 * that fails to load or disagrees with the pinned PV11 semantics digest throws
 * `MidgardUplcCapabilityError` (fail closed).
 */
export const tryLoadNativeUplcEvaluator = ():
  | MidgardUplcEvalProgram
  | undefined => tryLoadVerifiedNativeAddon()?.sync;

const resolveConfiguredNativeAddon = ():
  | VerifiedNativeUplcAddon
  | undefined => {
  if (typeof process !== "object" || process === null) return undefined;
  const mode = process.env.MIDGARD_UPLC_EVALUATOR?.trim() ?? "auto";
  if (mode === "wasm") return undefined;
  if (mode !== "auto" && mode !== "native") {
    throw new MidgardUplcCapabilityError(
      `Unsupported MIDGARD_UPLC_EVALUATOR=${mode}; expected auto, native, or wasm`,
    );
  }
  const addon = tryLoadVerifiedNativeAddon();
  if (addon !== undefined) return addon;
  if (mode === "native") {
    throw new MidgardUplcCapabilityError(
      "MIDGARD_UPLC_EVALUATOR=native requires the compiled midgard-uplc-evaluator.node addon",
    );
  }
  return undefined;
};

/**
 * Returns the verified native Rust N-API off-thread async evaluator when
 * available under the active `MIDGARD_UPLC_EVALUATOR` mode, or `undefined`
 * when running in WASM mode or when no native async binary is present.
 */
export const resolveNativeUplcAsyncEvaluator = ():
  | MidgardUplcEvalProgramAsync
  | undefined => resolveConfiguredNativeAddon()?.async;

export const resolveNativeUplcTxBatchEvaluator = ():
  | MidgardUplcEvalTxRedeemersAsync
  | undefined => resolveConfiguredNativeAddon()?.batchAsync;

export const resolveNativeValidationAddon = ():
  | NativeValidationAddon
  | undefined => resolveConfiguredNativeAddon()?.batchValidator;

/**
 * Resolves the active `eval_program_raw` backend according to
 * `MIDGARD_UPLC_EVALUATOR` (`"auto"` default, `"native"`, or `"wasm"`).
 */
export const resolveUplcProgramEvaluator = (
  wasmFallback: () => MidgardUplcEvalProgram,
): MidgardUplcEvalProgram =>
  resolveConfiguredNativeAddon()?.sync ?? wasmFallback();

export const defaultAvailableParallelism = (): number => {
  const host = nodeHostBuiltins();
  if (host !== undefined) return host.os.availableParallelism();
  const concurrency =
    typeof navigator === "object" ? navigator.hardwareConcurrency : undefined;
  return typeof concurrency === "number" &&
    Number.isSafeInteger(concurrency) &&
    concurrency > 0
    ? concurrency
    : 4;
};
