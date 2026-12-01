import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import { MIDGARD_PLUTUS_PROTOCOL_MAJOR_VERSION } from "./cek-builtin.pinned-evaluator.js";
import { MidgardUplcCapabilityError } from "./plutus-script-evaluator.capability-error.js";
import type {
  MidgardUplcEvalProgram,
  MidgardUplcEvalProgramAsync,
  MidgardUplcEvalTxRedeemersAsync,
} from "./plutus-script-evaluator.js";

/**
 * Exact `uplc_build_info().semanticsDigest` of the owner-approved PV11
 * `@lucid-evolution/uplc@0.5.3` evaluator (`colll78/aiken@2b206fb3`).
 */
export const PINNED_UPLC_SEMANTICS_DIGEST =
  "4bb8c1b89842447eeeec7886667322a0b673ee21dedebe43ab686688bc9aaecf";

type NativeUplcAddon = {
  readonly eval_program_raw?: unknown;
  readonly eval_program_raw_async?: unknown;
  readonly eval_tx_redeemers_async?: unknown;
  readonly uplc_build_info?: unknown;
};

type VerifiedNativeUplcAddon = {
  readonly sync: MidgardUplcEvalProgram;
  readonly async?: MidgardUplcEvalProgramAsync;
  readonly batchAsync?: MidgardUplcEvalTxRedeemersAsync;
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
const moduleLocation = (): {
  readonly dir: string;
  readonly requireBase: string;
} => {
  if (typeof __filename === "string") {
    return { dir: dirname(__filename), requireBase: __filename };
  }
  const filePath = fileURLToPath(import.meta.url);
  return { dir: dirname(filePath), requireBase: filePath };
};

const MODULE_LOCATION = moduleLocation();

const DEFAULT_ADDON_CANDIDATES: readonly string[] = [
  resolve(
    MODULE_LOCATION.dir,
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
    typeof addon.uplc_build_info !== "function"
  ) {
    throw new MidgardUplcCapabilityError(
      `Native UPLC addon at ${addonPath} lacks eval_program_raw or uplc_build_info`,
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
  return {
    sync: addon.eval_program_raw as MidgardUplcEvalProgram,
    ...(typeof addon.eval_program_raw_async === "function"
      ? { async: addon.eval_program_raw_async as MidgardUplcEvalProgramAsync }
      : {}),
    ...(typeof addon.eval_tx_redeemers_async === "function"
      ? {
          batchAsync:
            addon.eval_tx_redeemers_async as MidgardUplcEvalTxRedeemersAsync,
        }
      : {}),
  };
};

const loadAddonAt = (addonPath: string): VerifiedNativeUplcAddon => {
  const cached = loadedByPath.get(addonPath);
  if (cached !== undefined) return cached;
  let loaded: unknown;
  try {
    const require = createRequire(MODULE_LOCATION.requireBase);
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
  const explicitPath = process.env.MIDGARD_UPLC_NATIVE_PATH?.trim();
  if (explicitPath !== undefined && explicitPath.length > 0) {
    if (!existsSync(explicitPath)) {
      throw new MidgardUplcCapabilityError(
        `MIDGARD_UPLC_NATIVE_PATH does not exist: ${explicitPath}`,
      );
    }
    return loadAddonAt(explicitPath);
  }
  if (cachedDefaultAddon !== UNLOADED) return cachedDefaultAddon;
  for (const candidate of DEFAULT_ADDON_CANDIDATES) {
    if (existsSync(candidate)) {
      cachedDefaultAddon = loadAddonAt(candidate);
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

/**
 * Resolves the active `eval_program_raw` backend according to
 * `MIDGARD_UPLC_EVALUATOR` (`"auto"` default, `"native"`, or `"wasm"`).
 */
export const resolveUplcProgramEvaluator = (
  wasmFallback: () => MidgardUplcEvalProgram,
): MidgardUplcEvalProgram =>
  resolveConfiguredNativeAddon()?.sync ?? wasmFallback();
