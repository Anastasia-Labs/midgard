import { createHash } from "node:crypto";

import {
  MIDGARD_CONSENSUS_LIMITS,
  PLUTUS_V3_CANONICAL_COST_MODEL_VIEW,
} from "@al-ft/midgard-core";
import * as UPLC from "@lucid-evolution/uplc";

import { MIDGARD_PLUTUS_PROTOCOL_MAJOR_VERSION } from "./cek-builtin.pinned-evaluator.js";
import { storedFlatProgramBytes } from "./cek-program.unwrap-canonical-cbor-byte-string.js";
import { type MidgardCekScriptRun } from "./phase-b/cek-evaluation.js";
import { MidgardUplcCapabilityError } from "./plutus-script-evaluator.capability-error.js";
import {
  resolveNativeUplcAsyncEvaluator,
  resolveUplcProgramEvaluator,
} from "./plutus-script-evaluator.native.js";
import type {
  ScriptDecodePhase2Class,
  ScriptDecodeRecord,
} from "./script-decode.step-types.js";
import { scriptDecodeRecordOfScript } from "./script-decode.step-walk.js";
import type { LocalScriptEvalResult } from "./types.js";

export type MidgardUplcEvalProgramResult = {
  readonly ok: boolean;
  readonly cpu: bigint;
  readonly mem: bigint;
  readonly error_kind: number;
  readonly logs: readonly string[];
  readonly free?: () => void;
};
export type MidgardUplcEvalProgram = (
  programFlat: Uint8Array,
  argsCbor: Uint8Array[],
  language: number,
  protocolMajorVersion: number,
  costModel: BigInt64Array,
  budgetCpu: bigint,
  budgetMemory: bigint,
  strictBudget: boolean,
) => MidgardUplcEvalProgramResult;
export type MidgardUplcEvalProgramAsync = (
  programFlat: Uint8Array,
  argsCbor: Uint8Array[],
  language: number,
  protocolMajorVersion: number,
  costModel: BigInt64Array,
  budgetCpu: bigint,
  budgetMemory: bigint,
  strictBudget: boolean,
) => Promise<MidgardUplcEvalProgramResult>;

const PLUTUS_V3_CACHE_TAG = Uint8Array.of(3);
const MIDGARD_V1_CACHE_TAG = Uint8Array.of(128);

// Pre-computed once at module load so hot-path script evaluations never
// allocate a 350-element BigInt array + BigInt64Array per script.
const CANONICAL_COST_MODEL_I64 = BigInt64Array.from(
  PLUTUS_V3_CANONICAL_COST_MODEL_VIEW,
  BigInt,
);

const DEFAULT_EXECUTION_BUDGET = Object.freeze({
  cpu: BigInt(
    MIDGARD_CONSENSUS_LIMITS.minSupportedTransactionExecutionCpuUnits,
  ),
  memory: BigInt(
    MIDGARD_CONSENSUS_LIMITS.minSupportedTransactionExecutionMemoryUnits,
  ),
});

const wasmProgramEvaluator = (): MidgardUplcEvalProgram => {
  if (
    !("eval_program_raw" in UPLC) ||
    typeof UPLC.eval_program_raw !== "function"
  ) {
    throw new MidgardUplcCapabilityError(
      "Pinned @lucid-evolution/uplc lacks eval_program_raw; the owner-approved evaluator release is required",
    );
  }
  return UPLC.eval_program_raw as MidgardUplcEvalProgram;
};

// Local extraction cache only. The exact stored script determines its key;
// neither request-supplied identifiers nor material can substitute its bytes.
type DecodedProgram = {
  readonly record: Extract<ScriptDecodeRecord, { readonly k: "decoded" }>;
  readonly flatBytes: Buffer;
};
const flatByScriptHash = new Map<string, DecodedProgram>();
const CACHE_ENTRIES = 128;
const storedFlat = (run: MidgardCekScriptRun): DecodedProgram => {
  const hash = createHash("sha256")
    .update(
      run.scriptLanguage === "PlutusV3"
        ? PLUTUS_V3_CACHE_TAG
        : MIDGARD_V1_CACHE_TAG,
    )
    .update(run.scriptBytes)
    .digest("hex");
  const cached = flatByScriptHash.get(hash);
  if (cached !== undefined) {
    flatByScriptHash.delete(hash);
    flatByScriptHash.set(hash, cached);
    return cached;
  }
  const record = scriptDecodeRecordOfScript(
    run.scriptLanguage === "PlutusV3" ? 3 : 128,
    run.scriptBytes,
  );
  if (record.k === "refused")
    throw new MidgardUplcCapabilityError(
      "Phase B received a carried Plutus script that failed phase-one decoding",
    );
  const flat = { record, flatBytes: storedFlatProgramBytes(run.scriptBytes) };
  flatByScriptHash.set(hash, flat);
  if (flatByScriptHash.size > CACHE_ENTRIES)
    flatByScriptHash.delete(flatByScriptHash.keys().next().value!);
  return flat;
};

/** The phase-two class of a carried Plutus script's decode record. */
export const storedMidgardPlutusScriptPhase2Class = (
  run: MidgardCekScriptRun,
): ScriptDecodePhase2Class => storedFlat(run).record.phase2Class;

const wrapCapabilityError = (cause: unknown): never => {
  if (cause instanceof MidgardUplcCapabilityError) throw cause;
  throw new MidgardUplcCapabilityError(
    "UPLC script evaluation is unavailable",
    { cause },
  );
};

const prepareStoredScriptEvaluation = (
  run: MidgardCekScriptRun,
):
  | { readonly kind: "invalid"; readonly result: LocalScriptEvalResult }
  | {
      readonly kind: "ready";
      readonly flatBytes: Buffer;
      readonly budget: { readonly cpu: bigint; readonly memory: bigint };
    } => {
  const decoded = storedFlat(run);
  if (decoded.record.phase2Class !== 0) {
    return {
      kind: "invalid",
      result: {
        kind: "script_invalid",
        detail: `UPLC PV11 phase-two class ${decoded.record.phase2Class}`,
      },
    };
  }
  if (CANONICAL_COST_MODEL_I64.length !== 350) {
    throw new MidgardUplcCapabilityError(
      "PV11 requires the owner-approved 350-entry PlutusV3 cost model",
    );
  }
  return {
    kind: "ready",
    flatBytes: decoded.flatBytes,
    budget: run.executionBudget ?? DEFAULT_EXECUTION_BUDGET,
  };
};

const toLocalScriptEvalResult = (
  result: MidgardUplcEvalProgramResult,
): LocalScriptEvalResult => {
  try {
    if (
      typeof result.ok !== "boolean" ||
      typeof result.cpu !== "bigint" ||
      typeof result.mem !== "bigint" ||
      result.cpu < 0n ||
      result.mem < 0n ||
      !Number.isInteger(result.error_kind) ||
      ![0, 1, 2, 3].includes(result.error_kind) ||
      result.ok !== (result.error_kind === 0) ||
      !Array.isArray(result.logs) ||
      !result.logs.every((entry) => typeof entry === "string")
    ) {
      throw new TypeError(
        "UPLC evaluator returned an invalid execution result",
      );
    }
    return result.ok
      ? { kind: "accepted", budget: { cpu: result.cpu, memory: result.mem } }
      : {
          kind: "script_invalid",
          detail: `UPLC PV11 execution failed (${result.error_kind}): ${result.logs.join("; ")}`,
        };
  } finally {
    result.free?.();
  }
};

const invokeUplcEvaluator = <R>(
  evaluate: (
    programFlat: Uint8Array,
    argsCbor: Uint8Array[],
    language: number,
    protocolMajorVersion: number,
    costModel: BigInt64Array,
    budgetCpu: bigint,
    budgetMemory: bigint,
    strictBudget: boolean,
  ) => R,
  prepared: Extract<
    ReturnType<typeof prepareStoredScriptEvaluation>,
    { readonly kind: "ready" }
  >,
  contextCbor: Uint8Array,
): R =>
  evaluate(
    prepared.flatBytes,
    [contextCbor],
    3,
    MIDGARD_PLUTUS_PROTOCOL_MAJOR_VERSION,
    CANONICAL_COST_MODEL_I64,
    prepared.budget.cpu,
    prepared.budget.memory,
    false,
  );

/** Runs carried Flat directly with Cardano PV11 ledger budget semantics. */
export const evaluateStoredMidgardPlutusScript = (
  run: MidgardCekScriptRun,
): LocalScriptEvalResult => {
  try {
    const prepared = prepareStoredScriptEvaluation(run);
    if (prepared.kind === "invalid") return prepared.result;
    const evaluate = resolveUplcProgramEvaluator(wasmProgramEvaluator);
    return toLocalScriptEvalResult(
      invokeUplcEvaluator(evaluate, prepared, run.contextCbor),
    );
  } catch (cause) {
    return wrapCapabilityError(cause);
  }
};

/**
 * Runs carried Flat off the JS event loop on the native Rust thread pool when
 * available, falling back cleanly to the synchronous evaluator otherwise.
 */
export const evaluateStoredMidgardPlutusScriptAsync = async (
  run: MidgardCekScriptRun,
): Promise<LocalScriptEvalResult> => {
  try {
    const prepared = prepareStoredScriptEvaluation(run);
    if (prepared.kind === "invalid") return prepared.result;
    const evaluateAsync = resolveNativeUplcAsyncEvaluator();
    const raw =
      evaluateAsync === undefined
        ? invokeUplcEvaluator(
            resolveUplcProgramEvaluator(wasmProgramEvaluator),
            prepared,
            run.contextCbor,
          )
        : await invokeUplcEvaluator(evaluateAsync, prepared, run.contextCbor);
    return toLocalScriptEvalResult(raw);
  } catch (cause) {
    return wrapCapabilityError(cause);
  }
};
