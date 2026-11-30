import { decodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import { MIDGARD_CONSENSUS_PROFILE } from "@al-ft/midgard-core/consensus-profile";
import {
  evaluateMidgardCekVerdictAsync,
  evaluateMidgardTxRedeemers,
  type MidgardTxRedeemerEvaluation,
  resolveReplayConcurrency,
} from "@al-ft/midgard-validation/phase-b";
import type { PhaseBConfig } from "@al-ft/midgard-validation/types";
import { HttpServerRequest, HttpServerResponse } from "@effect/platform";
import { Effect, Option } from "effect";

import { canonicalSlotConfigForLucid } from "../../lucid-time.js";
import { NodeConfig } from "../../services/index.js";
import { Lucid } from "../../services/lucid.js";
import { MempoolLedgerCache } from "../../services/mempool-ledger-cache.mempool-ledger-cache-service.js";
import {
  readSubmitBodyWithProtocolLimit,
  requestMediaType,
  resolveSubmitIngressReservation,
  V1_SUBMISSION_MEDIA_TYPE,
} from "./submission-capacity.js";
import { SUBMIT_RETRY_AFTER_SECONDS } from "./submit.js";

const UNAVAILABLE = {
  status: 503,
  headers: { "retry-after": SUBMIT_RETRY_AFTER_SECONDS.toString() },
};

const evaluationBody = (evaluation: MidgardTxRedeemerEvaluation) =>
  evaluation.kind === "evaluated"
    ? {
        redeemers: evaluation.redeemers.map((redeemer) => ({
          tag: redeemer.tag,
          index: redeemer.index.toString(10),
          memory: redeemer.memory.toString(10),
          steps: redeemer.steps.toString(10),
        })),
      }
    : {
        error: "E_TX_EVALUATION_FAILED",
        detail: "Transaction scripts could not be evaluated",
      };

/**
 * Builds the `POST /tx/evaluate` handler: computes per-redeemer ex-units under
 * Phase B's cost accounting against the node's current ledger state using the
 * native Rust UPLC thread pool, bounded by `maxConcurrency` concurrent requests.
 */
export const makePostTxEvaluateHandler = (options?: {
  readonly maxConcurrency?: number;
  readonly evaluateCekVerdict?: NonNullable<PhaseBConfig["evaluateCekVerdict"]>;
}) => {
  const evaluateCekVerdict =
    options?.evaluateCekVerdict ?? evaluateMidgardCekVerdictAsync;
  let cachedSemaphore: Effect.Semaphore | null | undefined;
  const resolveSemaphore = () => {
    if (cachedSemaphore !== undefined) return cachedSemaphore;
    const raw =
      options?.maxConcurrency ??
      Math.max(1, Math.floor(resolveReplayConcurrency() / 2));
    const maxConcurrency = Math.floor(raw);
    cachedSemaphore =
      maxConcurrency > 0 ? Effect.unsafeMakeSemaphore(maxConcurrency) : null;
    return cachedSemaphore;
  };

  return Effect.gen(function* () {
    const request = yield* HttpServerRequest.HttpServerRequest;
    if (
      requestMediaType(request.headers["content-type"]) !==
      V1_SUBMISSION_MEDIA_TYPE
    ) {
      return yield* HttpServerResponse.json(
        { error: `Content-Type must be ${V1_SUBMISSION_MEDIA_TYPE}` },
        { status: 415 },
      );
    }
    const reservation = resolveSubmitIngressReservation(
      request.headers["content-length"],
    );
    if (reservation.kind !== "ready") {
      return yield* HttpServerResponse.json(
        { error: "Invalid or oversized Content-Length" },
        { status: reservation.kind === "too_large" ? 413 : 400 },
      );
    }
    const semaphore = resolveSemaphore();
    if (semaphore === null) {
      return yield* HttpServerResponse.json(
        { error: "Transaction evaluation capacity is full" },
        UNAVAILABLE,
      );
    }
    const permitted = yield* semaphore.withPermitsIfAvailable(1)(
      Effect.gen(function* () {
        const body = yield* Effect.either(
          readSubmitBodyWithProtocolLimit(request),
        );
        if (body._tag === "Left") {
          return yield* HttpServerResponse.json(
            { error: "Request body exceeded or failed the bounded read" },
            { status: 413 },
          );
        }
        const submission = yield* Effect.either(
          Effect.try(() =>
            decodeMidgardProofSubmission(Buffer.from(body.right)),
          ),
        );
        if (submission._tag === "Left") {
          return yield* HttpServerResponse.json(
            { error: "Invalid canonical V1 submission envelope" },
            { status: 400 },
          );
        }
        const nodeConfig = yield* NodeConfig;
        const { api: lucid } = yield* Lucid;
        const ledgerCache = yield* MempoolLedgerCache;
        const evaluation = yield* Effect.either(
          evaluateMidgardTxRedeemers({
            txCbor: submission.right.transactionCbor,
            readState: (outRefHexes) =>
              ledgerCache.readOutputs
                ? ledgerCache.readOutputs(outRefHexes)
                : ledgerCache.withPhaseBLock(
                    ledgerCache.currentState.pipe(
                      Effect.map(
                        (state) =>
                          new Map(
                            outRefHexes.flatMap((outRefHex) => {
                              const output = state.get(outRefHex);
                              return output === undefined
                                ? []
                                : [[outRefHex, output] as const];
                            }),
                          ),
                      ),
                    ),
                  ),
            expectedNetworkId: nodeConfig.NETWORK === "Mainnet" ? 1n : 0n,
            limits: MIDGARD_CONSENSUS_PROFILE.limits,
            config: {
              l1SlotConfig: canonicalSlotConfigForLucid(lucid),
              evaluateCekVerdict,
            },
          }),
        );
        if (evaluation._tag === "Left") {
          yield* Effect.logWarning(
            "tx evaluation unavailable: E_TX_EVALUATION_UNAVAILABLE",
          );
          return yield* HttpServerResponse.json(
            { error: "Transaction evaluation is unavailable" },
            UNAVAILABLE,
          );
        }
        return yield* HttpServerResponse.json(
          evaluationBody(evaluation.right),
          {
            status: evaluation.right.kind === "evaluated" ? 200 : 422,
          },
        );
      }),
    );
    return Option.isSome(permitted)
      ? permitted.value
      : yield* HttpServerResponse.json(
          { error: "Transaction evaluation capacity is full" },
          UNAVAILABLE,
        );
  });
};

/**
 * `POST /tx/evaluate`: the per-redeemer ex-units a draft transaction's
 * scripts spend under Phase B's cost accounting, against the node's current
 * ledger state. The body is a V1 submission envelope, as for `/submit`; the
 * draft's declared ex-units, fee and signatures are not checked.
 */
export const postTxEvaluateHandler = makePostTxEvaluateHandler();
