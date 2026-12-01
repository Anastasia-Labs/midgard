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
  resolveNativeUplcTxBatchEvaluator,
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
export type MidgardUplcTxRedeemerTask = {
  readonly scriptIndex: number;
  readonly redeemerCbor: Uint8Array;
  readonly scriptInfoCbor: Uint8Array;
  readonly budgetCpu: bigint;
  readonly budgetMem: bigint;
};
export type MidgardUplcEvalTxRedeemersAsync = (
  txInfoCbor: Uint8Array,
  scripts: Uint8Array[],
  tasks: MidgardUplcTxRedeemerTask[],
  language: number,
  protocolMajorVersion: number,
  costModel: BigInt64Array,
  strictBudget: boolean,
) => Promise<readonly MidgardUplcEvalProgramResult[]>;

const PLUTUS_V3_CACHE_TAG = Uint8Array.of(3);
const MIDGARD_V1_CACHE_TAG = Uint8Array.of(128);

// Pre-computed once at module load so hot-path script evaluations never
// allocate a 350-element BigInt array + BigInt64Array per script.
const CANONICAL_COST_MODEL_I64 = BigInt64Array.from(
  PLUTUS_V3_CANONICAL_COST_MODEL_VIEW,
  BigInt,
);
if (CANONICAL_COST_MODEL_I64.length !== 350) {
  throw new MidgardUplcCapabilityError(
    "PV11 requires the owner-approved 350-entry PlutusV3 cost model",
  );
}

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
const flatByScriptRef = new WeakMap<
  Uint8Array,
  { plutusV3?: DecodedProgram; midgardV1?: DecodedProgram }
>();
const flatByScriptHash = new Map<string, DecodedProgram>();
const CACHE_ENTRIES = 128;
const storedFlat = (
  scriptLanguage: "PlutusV3" | "MidgardV1",
  scriptBytes: Uint8Array,
): DecodedProgram => {
  let byRef = flatByScriptRef.get(scriptBytes);
  const refHit =
    scriptLanguage === "PlutusV3" ? byRef?.plutusV3 : byRef?.midgardV1;
  if (refHit !== undefined) return refHit;

  const hash = createHash("sha256")
    .update(
      scriptLanguage === "PlutusV3"
        ? PLUTUS_V3_CACHE_TAG
        : MIDGARD_V1_CACHE_TAG,
    )
    .update(scriptBytes)
    .digest("hex");
  let decoded = flatByScriptHash.get(hash);
  if (decoded !== undefined) {
    flatByScriptHash.delete(hash);
    flatByScriptHash.set(hash, decoded);
  } else {
    const record = scriptDecodeRecordOfScript(
      scriptLanguage === "PlutusV3" ? 3 : 128,
      scriptBytes,
    );
    if (record.k === "refused")
      throw new MidgardUplcCapabilityError(
        "Phase B received a carried Plutus script that failed phase-one decoding",
      );
    decoded = { record, flatBytes: storedFlatProgramBytes(scriptBytes) };
    flatByScriptHash.set(hash, decoded);
    if (flatByScriptHash.size > CACHE_ENTRIES)
      flatByScriptHash.delete(flatByScriptHash.keys().next().value!);
  }
  if (byRef === undefined) {
    byRef = {};
    flatByScriptRef.set(scriptBytes, byRef);
  }
  if (scriptLanguage === "PlutusV3") byRef.plutusV3 = decoded;
  else byRef.midgardV1 = decoded;
  return decoded;
};

/** The phase-two class of a carried Plutus script's decode record. */
export const storedMidgardPlutusScriptPhase2Class = (
  run: MidgardCekScriptRun,
): ScriptDecodePhase2Class =>
  storedFlat(run.scriptLanguage, run.scriptBytes).record.phase2Class;

const wrapCapabilityError = (cause: unknown): never => {
  if (cause instanceof MidgardUplcCapabilityError) throw cause;
  throw new MidgardUplcCapabilityError(
    "UPLC script evaluation is unavailable",
    { cause },
  );
};

const prepareStoredScriptEvaluation = (
  scriptLanguage: "PlutusV3" | "MidgardV1",
  scriptBytes: Uint8Array,
  executionBudget:
    | { readonly cpu: bigint; readonly memory: bigint }
    | undefined,
):
  | { readonly kind: "invalid"; readonly result: LocalScriptEvalResult }
  | {
      readonly kind: "ready";
      readonly flatBytes: Buffer;
      readonly budget: { readonly cpu: bigint; readonly memory: bigint };
    } => {
  const decoded = storedFlat(scriptLanguage, scriptBytes);
  if (decoded.record.phase2Class !== 0) {
    return {
      kind: "invalid",
      result: {
        kind: "script_invalid",
        detail: `UPLC PV11 phase-two class ${decoded.record.phase2Class}`,
      },
    };
  }
  return {
    kind: "ready",
    flatBytes: decoded.flatBytes,
    budget: executionBudget ?? DEFAULT_EXECUTION_BUDGET,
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
    const prepared = prepareStoredScriptEvaluation(
      run.scriptLanguage,
      run.scriptBytes,
      run.executionBudget,
    );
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
    const prepared = prepareStoredScriptEvaluation(
      run.scriptLanguage,
      run.scriptBytes,
      run.executionBudget,
    );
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

export const hasNativeUplcTxBatchEvaluator = (): boolean =>
  resolveNativeUplcTxBatchEvaluator() !== undefined;

/**
 * Evaluates a transaction's redeemers sharing one `txInfoCbor` in a single
 * native Rust N-API call, deduplicating script bytes and decoding `txInfo`
 * once on the native pool. Returns `undefined` if the batch entrypoint is
 * unavailable so callers can fall back to per-script evaluation.
 */
export const evaluateStoredMidgardPlutusTxBatchAsync = async (input: {
  readonly txInfoCbor: Uint8Array;
  readonly tasks: readonly {
    readonly scriptLanguage: "PlutusV3" | "MidgardV1";
    readonly scriptBytes: Uint8Array;
    readonly redeemerCbor: Uint8Array;
    readonly scriptInfoCbor: Uint8Array;
    readonly executionBudget?: {
      readonly cpu: bigint;
      readonly memory: bigint;
    };
  }[];
}): Promise<readonly LocalScriptEvalResult[] | undefined> => {
  const evaluateBatch = resolveNativeUplcTxBatchEvaluator();
  if (evaluateBatch === undefined) return undefined;
  try {
    const results = new Array<LocalScriptEvalResult>(input.tasks.length);
    const scripts: Uint8Array[] = [];
    const scriptIndexByFlat = new Map<Uint8Array, number>();
    const nativeTasks: MidgardUplcTxRedeemerTask[] = [];
    const nativeResultIndices: number[] = [];

    for (let i = 0; i < input.tasks.length; i += 1) {
      const task = input.tasks[i]!;
      const prepared = prepareStoredScriptEvaluation(
        task.scriptLanguage,
        task.scriptBytes,
        task.executionBudget,
      );
      if (prepared.kind === "invalid") {
        results[i] = prepared.result;
        continue;
      }
      let scriptIndex = scriptIndexByFlat.get(prepared.flatBytes);
      if (scriptIndex === undefined) {
        scriptIndex = scripts.length;
        scripts.push(prepared.flatBytes);
        scriptIndexByFlat.set(prepared.flatBytes, scriptIndex);
      }
      nativeTasks.push({
        scriptIndex,
        redeemerCbor: task.redeemerCbor,
        scriptInfoCbor: task.scriptInfoCbor,
        budgetCpu: prepared.budget.cpu,
        budgetMem: prepared.budget.memory,
      });
      nativeResultIndices.push(i);
    }

    if (nativeTasks.length > 0) {
      const rawResults = await evaluateBatch(
        input.txInfoCbor,
        scripts,
        nativeTasks,
        3,
        MIDGARD_PLUTUS_PROTOCOL_MAJOR_VERSION,
        CANONICAL_COST_MODEL_I64,
        false,
      );
      if (rawResults.length !== nativeResultIndices.length) {
        throw new TypeError(
          `UPLC batch evaluator returned ${rawResults.length} results for ${nativeResultIndices.length} tasks`,
        );
      }
      for (let i = 0; i < rawResults.length; i += 1) {
        results[nativeResultIndices[i]!] = toLocalScriptEvalResult(
          rawResults[i]!,
        );
      }
    }
    return results;
  } catch (cause) {
    return wrapCapabilityError(cause);
  }
};
