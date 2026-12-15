/**
 * Checks one entry: rebuilds its transaction's script runs, and their
 * script contexts (the import builds none), from the stored material
 * (`ImportCheckMaterial`) with the same validation pipeline the import
 * replayed it with, and evaluates each run through `evaluate`
 * instead of the committed verdict. Only a script verdict comes out of a
 * rebuild that differs from the import's: any other rejection, or a
 * rebuild that fails, is a fault.
 */
import { createHash } from "node:crypto";

import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import { yieldToEventLoop } from "@al-ft/midgard-fault-proofs/block-replay";
import { decodeMidgardSubmittedNativeTxFromCanonicalCbor } from "@al-ft/midgard-validation/ledger-tx/codec";
import {
  type MidgardCekVerdictRequest,
  ScriptEvaluationIndeterminateError,
} from "@al-ft/midgard-validation/phase-b";
import {
  type LocalScriptEvalResult,
  RejectCodes,
} from "@al-ft/midgard-validation/types";
import { midgardOutRefToCborHex } from "@al-ft/midgard-validation/validation-candidate";
import { replayValidationVerdictEvent } from "@al-ft/midgard-validation/validation-machine";
import { Effect, Either } from "effect";

import { type ImportCheckMaterial } from "../database/importChecks.js";
import { type ImportCheckOutcome } from "./evaluator.js";

/**
 * - `accepted`: every run accepted within its declared budget;
 * - `rejected`: a run rejected or over its declared budget;
 * - `fault`: a run faulted (with its script's sha256), or the rebuild
 *   failed or disagreed with the import;
 * - `timeout`: a run was killed at its kill, so no verdict was reached;
 * - `cancelled`: a run was not started in time.
 */
export type ImportCheckVerdict =
  | Readonly<{ kind: "accepted" }>
  | Readonly<{ kind: "rejected"; detail: string }>
  | Readonly<{ kind: "fault"; detail: string; scriptHash?: Buffer }>
  | Readonly<{ kind: "timeout"; detail: string }>
  | Readonly<{ kind: "cancelled" }>;

/** Use one canonical decode for lookup and replay. If decoding fails,
 * replay the original bytes so the normal failure path names the fault. */
export const decodeImportCheck = (transactionCbor: Buffer) => {
  try {
    const preDecodedNormalTx =
      decodeMidgardSubmittedNativeTxFromCanonicalCbor(transactionCbor);
    const { spendInputs, referenceInputs } =
      preDecodedNormalTx.submittedTx.ledgerTx;
    return {
      preDecodedNormalTx,
      outRefs: [...spendInputs, ...referenceInputs].map((ref) =>
        midgardOutRefToCborHex(ref),
      ),
    };
  } catch {
    return { preDecodedNormalTx: undefined, outRefs: [] };
  }
};

class ImportCheckRunStopped extends Error {
  constructor(readonly verdict: ImportCheckVerdict) {
    super("import check run stopped");
    this.name = "ImportCheckRunStopped";
  }
}

/** Rebuilds `material`'s runs and evaluates them through `evaluate`. */
export const rebuildAndEvaluate = (
  transactionId: Buffer,
  material: ImportCheckMaterial &
    Pick<ReturnType<typeof decodeImportCheck>, "preDecodedNormalTx">,
  evaluate: (
    run: MidgardCekVerdictRequest,
  ) => Effect.Effect<ImportCheckOutcome>,
  bucketConcurrency = 1,
): Effect.Effect<ImportCheckVerdict> =>
  Effect.gen(function* () {
    const replay = yield* replayValidationVerdictEvent({
      canonicalTransactionCbor: material.transactionCbor,
      preDecodedNormalTx: material.preDecodedNormalTx,
      ledgerWitnessEntries: material.outputs,
      ...material.context,
      sourceKind: "normal",
      bucketConcurrency,
      // Each run's context is built on this thread: give the event loop a
      // turn between runs (`Effect.yieldNow` would run no timer or I/O).
      // Non-evaluated outcomes return `indeterminate` (rather than failing
      // early) so concurrent intra-tx runs finish without orphaned worker jobs
      // and Phase B folds outcomes in canonical `executionIndex` order.
      evaluateScriptRun: (run) =>
        Effect.zipRight(yieldToEventLoop, evaluate(run)).pipe(
          Effect.map((outcome): LocalScriptEvalResult => {
            if (outcome.kind === "evaluated") return outcome.result;
            const verdict: ImportCheckVerdict =
              outcome.kind !== "fault"
                ? outcome
                : {
                    kind: "fault",
                    detail: outcome.detail,
                    scriptHash: createHash("sha256")
                      .update(run.scriptBytes)
                      .digest(),
                  };
            return {
              kind: "indeterminate",
              detail: "import check run stopped",
              cause: new ImportCheckRunStopped(verdict),
            };
          }),
        ),
    }).pipe(
      Effect.catchAllDefect((defect) =>
        Effect.fail(new Error(formatUnknownError(defect))),
      ),
      Effect.either,
    );
    if (Either.isLeft(replay)) {
      if (
        replay.left instanceof ScriptEvaluationIndeterminateError &&
        replay.left.cause instanceof ImportCheckRunStopped
      )
        return replay.left.cause.verdict;
      return {
        kind: "fault",
        detail: `rebuild failed: ${replay.left.message}`,
      };
    }
    if (!replay.right.transactionId.equals(transactionId))
      return { kind: "fault", detail: "rebuild differs from the import" };
    const rejection = replay.right.rejection;
    if (rejection === undefined) return { kind: "accepted" };
    if (rejection.code === RejectCodes.PlutusScriptInvalid)
      return { kind: "rejected", detail: rejection.detail ?? rejection.code };
    return {
      kind: "fault",
      detail: `rebuild differs from the import: ${rejection.code}`,
    };
  });
