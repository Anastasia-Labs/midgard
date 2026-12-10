import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  findLedgerSignatureVerifierUnavailable,
} from "@al-ft/midgard-core";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import {
  type L1SlotConfig,
  parseL1SlotConfig,
} from "@al-ft/midgard-core/l1-slot-config";
import { Cause, Effect } from "effect";

import { awaitLedgerEd25519SignatureReady } from "../ledger-ed25519-ready.js";
import {
  validatePhaseASingle,
  validatePhaseASingleDecoded,
} from "../phase-a.js";
import {
  runPhaseBValidationWithPatch,
  type UTxOStatePatch,
} from "../phase-b.js";
import {
  type LocalScriptEvaluation,
  type MidgardCommittedScriptRun,
  type PhaseBConfig,
  type QueuedTx,
  type RejectedTx,
} from "../types.js";
import { type ValidationMachineLedgerEntry } from "./ledger-mutation.js";

export type ValidationVerdictEventInput = Readonly<{
  canonicalTransactionCbor: Buffer;
  /** Every ledger entry the transaction may resolve, keyed by out-ref. */
  ledgerWitnessEntries: readonly ValidationMachineLedgerEntry[];
  /**
   * The block's clock for validity: its state-queue node's authenticated
   * `block_time`. The trace context's third element also carries this value,
   * but the on-chain validation claim derives that element from `header.end_time`
   * (`validation_claim_v1.derive_validation_context_cbor`), so the two can
   * differ for the validation-trace family (00000006).
   */
  blockTimeMs: number;
  expectedNetworkId: bigint;
  minFeeA: bigint;
  minFeeB: bigint;
  blockSlot: bigint;
  /** The deployment manifest's slot mapping (see `PhaseBConfig`). */
  l1SlotConfig: L1SlotConfig;
  sourceKind: "normal" | "forced";
  /** "proof" captures every CEK step for a validation-machine trace;
   * verdict-only callers leave the default. */
  cekExecutionMode?: PhaseBConfig["cekExecutionMode"];
  /**
   * Replays the transaction by its committed Accepted verdict: no script is
   * run and no script context is built. Each script run is handed here
   * instead, without its context (a later check rebuilds it), and counts as
   * accepted within its declared budget. Every other check runs as in a
   * full replay. Only for verdict mode.
   */
  committedScriptRun?: (run: MidgardCommittedScriptRun) => void;
  /**
   * Runs each script run through this hook instead of the in-process
   * executor; a failure of the hook fails the replay. Every other check runs
   * as in a full replay. Only for verdict mode, and not with
   * `committedScriptRun`.
   */
  evaluateScriptRun?: NonNullable<PhaseBConfig["evaluateCekVerdict"]>;
  /**
   * Optional pre-decoded normal transaction from
   * `decodeMidgardSubmittedNativeTxFromCanonicalCbor(canonicalTransactionCbor)`
   * to avoid repeating CBOR decoding and consensus checks during block replay.
   */
  preDecodedNormalTx?: Parameters<typeof validatePhaseASingleDecoded>[1] &
    Readonly<{
      consensusValidated?: boolean;
    }>;
  /**
   * Optional pre-validated Phase A result (e.g. from parallel block-replay
   * worker threads) to skip repeating decode, consensus, and Ed25519 checks.
   */
  preValidatedPhaseA?: ReturnType<typeof validatePhaseASingleDecoded>;
  /**
   * Optional pre-indexed map of out-ref hex -> canonical output CBOR. When
   * provided, Phase B reads it directly instead of re-encoding
   * `ledgerWitnessEntries`.
   */
  resolvedLedgerOutputs?: ReadonlyMap<string, Buffer>;
  /**
   * Concurrency bound for intra-transaction script evaluation when
   * `evaluateScriptRun` is provided. Defaults to `1`.
   */
  bucketConcurrency?: number;
}>;

export type ValidationVerdictEvent = Readonly<{
  transactionId: Buffer;
  verdict: "accepted" | "rejected";
  rejection?: RejectedTx;
  statePatch: UTxOStatePatch;
  scriptEvaluations: readonly LocalScriptEvaluation[];
}>;

/**
 * Derives one event's canonical verdict and ledger patch with the shared
 * Phase A/B pipeline, without building a validation-machine trace.
 *
 * It waits for the ledger's Ed25519 verifier first. A fault of the verifier
 * fails with `LedgerSignatureVerifierUnavailableError` (the original error
 * its cause), a fault of this process and never a verdict on the event.
 */
export const replayValidationVerdictEvent = (
  input: ValidationVerdictEventInput,
): Effect.Effect<ValidationVerdictEvent, Error> =>
  Effect.gen(function* () {
    const preValidated =
      input.sourceKind === "normal" ? input.preValidatedPhaseA : undefined;
    if (preValidated === undefined) {
      yield* awaitLedgerEd25519SignatureReady;
    }
    const snapshot = yield* Effect.try(() => {
      if (input.sourceKind !== "normal" && input.sourceKind !== "forced") {
        throw new Error("event replay requires an exact source commitment");
      }
      const canonicalTransactionCbor =
        preValidated !== undefined &&
        Buffer.isBuffer(input.canonicalTransactionCbor)
          ? input.canonicalTransactionCbor
          : Buffer.from(input.canonicalTransactionCbor);
      const preDecoded =
        input.sourceKind === "normal" ? input.preDecodedNormalTx : undefined;
      const rawTxId =
        preValidated !== undefined
          ? "code" in preValidated
            ? preValidated.txId
            : preValidated.ledgerTx.txId
          : preDecoded !== undefined
            ? preDecoded.submittedTx.ledgerTx.txId
            : input.sourceKind === "forced"
              ? deriveMidgardForcedTxFaultEvidenceMaterial(
                  canonicalTransactionCbor,
                ).transactionId
              : computeMidgardNativeTxId(
                  decodeMidgardNativeTxFullFromCanonicalCbor(
                    canonicalTransactionCbor,
                  ).compact,
                );
      return {
        canonicalTransactionCbor,
        preDecoded,
        transactionId:
          preValidated !== undefined && Buffer.isBuffer(rawTxId)
            ? rawTxId
            : Buffer.from(rawTxId),
        l1SlotConfig: parseL1SlotConfig(input.l1SlotConfig),
      };
    });
    const phaseA =
      preValidated !== undefined
        ? preValidated
        : yield* Effect.try({
            try: () => {
              const queued: QueuedTx = {
                sourceKind: input.sourceKind,
                txId: snapshot.transactionId,
                txCbor: snapshot.canonicalTransactionCbor,
                arrivalSeq: 0n,
                createdAt: new Date(input.blockTimeMs),
              };
              return snapshot.preDecoded !== undefined
                ? validatePhaseASingleDecoded(
                    queued,
                    snapshot.preDecoded,
                    {
                      expectedNetworkId: input.expectedNetworkId,
                      minFeeA: input.minFeeA,
                      minFeeB: input.minFeeB,
                    },
                    {
                      skipConsensusCheck:
                        snapshot.preDecoded.consensusValidated,
                    },
                  )
                : validatePhaseASingle(queued, {
                    expectedNetworkId: input.expectedNetworkId,
                    minFeeA: input.minFeeA,
                    minFeeB: input.minFeeB,
                  });
            },
            catch: (cause) =>
              findLedgerSignatureVerifierUnavailable(cause) ??
              new Cause.UnknownException(cause),
          });
    const scriptEvaluations: LocalScriptEvaluation[] = [];
    const committedScriptRun = input.committedScriptRun;
    const evaluateScriptRun = input.evaluateScriptRun;
    if (committedScriptRun !== undefined && evaluateScriptRun !== undefined) {
      return yield* Effect.fail(
        new Error("a replay takes one script-run hook at most"),
      );
    }
    if (
      (committedScriptRun !== undefined || evaluateScriptRun !== undefined) &&
      (input.cekExecutionMode ?? "verdict") !== "verdict"
    ) {
      return yield* Effect.fail(
        new Error("a script-run hook runs in verdict mode only"),
      );
    }
    if ("code" in phaseA) {
      return {
        transactionId: snapshot.transactionId,
        verdict: "rejected" as const,
        rejection: phaseA,
        statePatch: { deletedOutRefs: [], upsertedOutRefs: [] },
        scriptEvaluations,
      };
    }
    const ledgerOutputs =
      input.resolvedLedgerOutputs ??
      new Map(
        input.ledgerWitnessEntries.map(({ outRef, output }) => [
          Buffer.from(outRef).toString("hex"),
          Buffer.from(output),
        ]),
      );
    const phaseB = yield* runPhaseBValidationWithPatch(
      [phaseA],
      ledgerOutputs,
      {
        nowCardanoSlotNo: input.blockSlot,
        l1SlotConfig: snapshot.l1SlotConfig,
        bucketConcurrency: input.bucketConcurrency ?? 1,
        enforceScriptBudget: true,
        ...(input.cekExecutionMode === undefined
          ? {}
          : { cekExecutionMode: input.cekExecutionMode }),
        ...(committedScriptRun !== undefined
          ? { committedScriptRun }
          : evaluateScriptRun === undefined
            ? {
                onScriptEvaluated: (_txId, evaluation) =>
                  scriptEvaluations.push(evaluation),
              }
            : { evaluateCekVerdict: evaluateScriptRun }),
      },
    );
    if (phaseB.accepted.length + phaseB.rejected.length !== 1) {
      return yield* Effect.fail(
        new Error("event replay must produce exactly one canonical verdict"),
      );
    }
    const rejection = phaseB.rejected[0];
    if (
      rejection !== undefined &&
      (phaseB.statePatch.deletedOutRefs.length !== 0 ||
        phaseB.statePatch.upsertedOutRefs.length !== 0)
    ) {
      return yield* Effect.fail(
        new Error("rejected event replay produced a ledger mutation"),
      );
    }
    return {
      transactionId: snapshot.transactionId,
      verdict:
        rejection === undefined ? ("accepted" as const) : ("rejected" as const),
      rejection,
      statePatch: phaseB.statePatch,
      scriptEvaluations,
    };
  });
