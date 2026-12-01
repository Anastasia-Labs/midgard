import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { Effect } from "effect";

import { decodeMidgardSubmittedTxFromCanonicalCbor } from "../ledger-tx/codec.js";
import { findRedeemerByPointer } from "../midgard-redeemers.js";
import { type PhaseBConfig } from "../types.js";
import { buildPhaseAValidatedTx } from "../validation-candidate.js";
import { buildNodes } from "./candidate-graph.js";
import {
  evaluateMidgardCekVerdictAsync,
  evaluateTxScriptsNativeBatch,
  resolveReplayConcurrency,
  runScriptExecution,
  scriptExecutionContextCbor,
} from "./cek-evaluation.js";
import { resolveCandidateInputs } from "./input-resolution.js";
import { discoverLocalScriptExecutions } from "./script-discovery.js";
import { collectScriptSources } from "./script-sources.js";

/** The budget one redeemer's script spent. */
export type MidgardRedeemerBudget = {
  readonly tag: number;
  readonly index: bigint;
  readonly memory: bigint;
  readonly steps: bigint;
};

export type MidgardTxRedeemerEvaluation =
  | {
      readonly kind: "evaluated";
      readonly redeemers: readonly MidgardRedeemerBudget[];
    }
  | { readonly kind: "failed"; readonly detail: string };

/**
 * Spends each Plutus redeemer of a draft transaction against the given
 * state, under the cost accounting Phase B charges. Every script runs over
 * the context Phase B builds and with the per-transaction cap as its budget,
 * so the budgets returned are what Phase B spends once declared. Signatures,
 * fee and the script integrity hash are not checked: they depend on the
 * ex-units this call computes. Native scripts are not run.
 */
export const evaluateMidgardTxRedeemers = (input: {
  readonly txCbor: Uint8Array;
  /**
   * Reads the outputs at the given out-refs from one consistent ledger
   * state; a missing out-ref is left out of the map.
   */
  readonly readState: (
    outRefHexes: readonly string[],
  ) => Effect.Effect<ReadonlyMap<string, Buffer>, Error>;
  readonly expectedNetworkId: bigint;
  readonly limits: {
    readonly minSupportedTransactionExecutionMemoryUnits: number;
    readonly minSupportedTransactionExecutionCpuUnits: number;
  };
  readonly config: Pick<
    PhaseBConfig,
    "l1SlotConfig" | "evaluateCekVerdict" | "maxScriptExecutionSteps"
  >;
}): Effect.Effect<MidgardTxRedeemerEvaluation, Error> =>
  Effect.gen(function* () {
    const failed = (detail: string): MidgardTxRedeemerEvaluation => ({
      kind: "failed",
      detail,
    });
    let candidate;
    try {
      const submitted = decodeMidgardSubmittedTxFromCanonicalCbor(
        Buffer.from(input.txCbor),
      );
      candidate = buildPhaseAValidatedTx({
        sourceKind: "normal",
        ledgerTx: submitted.ledgerTx,
        expectedNetworkId: input.expectedNetworkId,
        txCbor: submitted.txCbor,
        arrivalSeq: 0n,
        createdAt: new Date(0),
        redeemerWitnessHash: submitted.commitments.redeemerWitnessHash,
      });
    } catch (cause) {
      return failed(`undecodable transaction: ${String(cause)}`);
    }
    const node = buildNodes([candidate])[0]!;
    const state = yield* input.readState([
      ...node.spentOutRefs,
      ...node.referenceOutRefs,
    ]);
    const stateValue = (outRefHex: string): Buffer | undefined =>
      state.get(outRefHex);
    // Redeemer evaluation does not check spend signers.
    const resolved = resolveCandidateInputs(node, stateValue);
    if ("code" in resolved) {
      return failed(`${resolved.code}: ${resolved.detail ?? ""}`);
    }
    // Draft evaluation runs before Ed25519 signing, so populate the context's
    // extra_signatories with every key that will sign the submitted tx:
    // already-attached witnesses, body required_signers, and spent key inputs.
    const draftSignatories = new Set<string>([
      ...candidate.derived.witnessKeyHashHexes,
      ...candidate.ledgerTx.requiredSignerHashes.map((hash) =>
        Buffer.from(hash).toString("hex"),
      ),
      ...resolved.spentSignerHashes,
    ]);
    const discovered = discoverLocalScriptExecutions(
      node,
      collectScriptSources(node, resolved),
      resolved,
      draftSignatories,
      input.config.l1SlotConfig,
    );
    if (discovered.kind === "rejected") {
      return failed(`${discovered.code}: ${discovered.detail}`);
    }
    if (discovered.unusedRedeemer !== undefined) {
      const { code, detail } = discovered.unusedRedeemer;
      return failed(`${code}: ${detail}`);
    }
    const cap = {
      memory: BigInt(input.limits.minSupportedTransactionExecutionMemoryUnits),
      cpu: BigInt(input.limits.minSupportedTransactionExecutionCpuUnits),
    };
    const maxSteps =
      input.config.maxScriptExecutionSteps ??
      MIDGARD_CONSENSUS_LIMITS.maxValidationMachineStepCount;
    const redeemersList = discovered.contextView.redeemers.map(
      (entry) => entry.redeemer,
    );
    const tasks: {
      readonly index: number;
      readonly execution: (typeof discovered.executions)[number];
      readonly redeemer: (typeof redeemersList)[number];
    }[] = [];
    for (const [index, execution] of discovered.executions.entries()) {
      if (execution.resolved.version === "NativeCardano") continue;
      if (
        execution.resolved.version === "PlutusV3" &&
        execution.purpose.kind === "receive"
      ) {
        return failed("ReceivingScript requires MidgardV1 context");
      }
      const redeemer = findRedeemerByPointer(redeemersList, execution.pointer)!;
      tasks.push({ index, execution, redeemer });
    }
    const useNativeBatch =
      input.config.evaluateCekVerdict === evaluateMidgardCekVerdictAsync &&
      tasks.length > 0;
    const batchResults = useNativeBatch
      ? yield* evaluateTxScriptsNativeBatch(
          discovered.contextView,
          tasks.map((task) => ({
            execution: task.execution,
            redeemer: task.redeemer,
            executionBudget: cap,
          })),
        )
      : undefined;
    const concurrency =
      input.config.evaluateCekVerdict !== undefined
        ? resolveReplayConcurrency()
        : 1;
    const evaluated =
      batchResults !== undefined
        ? tasks.map((task, index) => ({ task, result: batchResults[index]! }))
        : yield* Effect.forEach(
            tasks,
            (task) =>
              runScriptExecution(
                {
                  scriptBytes: task.execution.resolved.source.scriptBytes,
                  scriptLanguage: task.execution.resolved.version as
                    | "PlutusV3"
                    | "MidgardV1",
                  contextCbor: scriptExecutionContextCbor(
                    discovered.contextView,
                    task.execution,
                    task.redeemer,
                  ),
                  executionBudget: cap,
                  executionIndex: BigInt(task.index),
                  maxSteps,
                },
                input.config,
              ).pipe(Effect.map(({ result }) => ({ task, result }))),
            { concurrency },
          );
    const redeemers: MidgardRedeemerBudget[] = [];
    let totalMemory = 0n;
    let totalCpu = 0n;
    for (const { task, result } of evaluated) {
      const { execution, redeemer } = task;
      const pointer = `${execution.purpose.kind} redeemer ${redeemer.tag}:${redeemer.index}`;
      if (result.kind === "indeterminate") {
        return yield* Effect.fail(new Error(result.detail));
      }
      if (result.kind !== "accepted") {
        return failed(`${pointer}: ${result.detail}`);
      }
      totalMemory += result.budget.memory;
      totalCpu += result.budget.cpu;
      if (totalMemory > cap.memory || totalCpu > cap.cpu) {
        return failed(`${pointer}: exceeds the per-transaction ex-units cap`);
      }
      redeemers.push({
        tag: redeemer.tag,
        index: redeemer.index,
        memory: result.budget.memory,
        steps: result.budget.cpu,
      });
    }
    return { kind: "evaluated", redeemers };
  });
