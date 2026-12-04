import { decodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import {
  decodeMidgardSpendInputItem,
  decodeMidgardTxOutput,
  encodeMidgardSpendInputItem,
} from "@al-ft/midgard-core/codec";
import { MIDGARD_CONSENSUS_PROFILE } from "@al-ft/midgard-core/consensus-profile";
import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import type { LedgerStore } from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  evaluateMidgardCekVerdictAsync,
  evaluateMidgardTxRedeemers,
  type MidgardTxRedeemerEvaluation,
  resolveReplayConcurrency,
} from "@al-ft/midgard-validation/phase-b";
import type { PhaseBConfig } from "@al-ft/midgard-validation/types";
import { Effect } from "effect";

import type { MgNodeProjectionStore } from "../projection/store.js";
import type { MgNodeSoftOverlay } from "../soft-feed/overlay.js";
import {
  SUBMIT_RETRY_AFTER_SECONDS,
  V1_SUBMISSION_MEDIA_TYPE,
} from "../submit/router.js";
import {
  type MgNodeHeadParam,
  parseFixedHexParam,
  parseHexBytes,
  requestMediaType,
  type ResolvedHeadMode,
  resolveHeadMode,
  SOFT_FEED_DISABLED_ERROR,
} from "./params.js";

export const MAX_ADDITIONAL_UTXOS = 256;
export const MAX_EVALUATE_JSON_BODY_BYTES = 1_048_576;

export type EvaluateServiceOptions = Readonly<{
  projection: MgNodeProjectionStore;
  softOverlay?: MgNodeSoftOverlay;
  ledgerStore?: LedgerStore;
  expectedNetworkId: bigint;
  l1SlotConfig: L1SlotConfig;
  maxConcurrency?: number;
  evaluateCekVerdict?: NonNullable<PhaseBConfig["evaluateCekVerdict"]>;
}>;

export type EvaluateHttpResult = Readonly<{
  status: number;
  body: Readonly<Record<string, unknown>>;
  headers?: Readonly<Record<string, string>>;
}>;

export type EvaluatePrecheckResult =
  | Readonly<{
      ok: true;
      mediaType: typeof V1_SUBMISSION_MEDIA_TYPE | "application/json";
      mode: ResolvedHeadMode;
    }>
  | Readonly<{ ok: false; response: EvaluateHttpResult }>;

const UNAVAILABLE_HEADERS: Readonly<Record<string, string>> = {
  "retry-after": SUBMIT_RETRY_AFTER_SECONDS.toString(),
};

/**
 * Parses Ogmios-style `additionalUtxos` entries into a map of canonical 38-byte
 * outref hex -> canonical Midgard tx output CBOR.
 * Accepts either `{ outref, outputCbor }` or `{ txHash, outputIndex, outputCbor }`.
 */
export const parseAdditionalUtxos = (
  raw: unknown,
): ReadonlyMap<string, Buffer> => {
  const map = new Map<string, Buffer>();
  if (raw === undefined) return map;
  if (!Array.isArray(raw)) {
    throw new Error("additionalUtxos must be an array");
  }
  if (raw.length > MAX_ADDITIONAL_UTXOS) {
    throw new Error(
      `additionalUtxos must contain at most ${MAX_ADDITIONAL_UTXOS.toString()} entries`,
    );
  }
  for (let i = 0; i < raw.length; i += 1) {
    const item = raw[i];
    if (typeof item !== "object" || item === null || Array.isArray(item)) {
      throw new Error(`additionalUtxos[${i.toString()}] must be an object`);
    }
    const record = item as Record<string, unknown>;
    let outRefBuf: Buffer;
    if (record.outref !== undefined) {
      const parsed = parseFixedHexParam(
        typeof record.outref === "string" ? record.outref : null,
        38,
      );
      if (parsed === null) {
        throw new Error(
          `additionalUtxos[${i.toString()}].outref must be 38-byte hex`,
        );
      }
      decodeMidgardSpendInputItem(parsed);
      outRefBuf = parsed;
    } else {
      const txHashBuf = parseFixedHexParam(
        typeof record.txHash === "string" ? record.txHash : null,
        32,
      );
      const outputIndex = record.outputIndex;
      if (
        txHashBuf === null ||
        typeof outputIndex !== "number" ||
        !Number.isSafeInteger(outputIndex) ||
        outputIndex < 0 ||
        outputIndex > 0xffff
      ) {
        throw new Error(
          `additionalUtxos[${i.toString()}] must specify valid outref or txHash+outputIndex`,
        );
      }
      outRefBuf = encodeMidgardSpendInputItem({
        txId: txHashBuf,
        outputIndex,
      });
    }
    const outputBuf = parseHexBytes(
      record.outputCbor,
      `additionalUtxos[${i.toString()}].outputCbor`,
    );
    // Validate canonical Midgard output CBOR at the HTTP boundary.
    decodeMidgardTxOutput(outputBuf);
    map.set(outRefBuf.toString("hex"), outputBuf);
  }
  return map;
};

const formatEvaluationBody = (
  evaluation: MidgardTxRedeemerEvaluation,
): Readonly<Record<string, unknown>> =>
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
        detail: evaluation.detail,
      };

/**
 * Local `POST /tx/evaluate` engine for `mg-node`:
 * runs `evaluateMidgardTxRedeemers` over the native Rust UPLC pool against
 * `mg-node`'s projected UTxO state overlaid with optional `additionalUtxos`.
 */
export const createLocalTxEvaluator = (options: EvaluateServiceOptions) => {
  const maxConcurrency = Math.max(
    0,
    Math.floor(
      options.maxConcurrency ??
        Math.max(1, Math.floor(resolveReplayConcurrency() / 2)),
    ),
  );
  const evaluateCekVerdict =
    options.evaluateCekVerdict ?? evaluateMidgardCekVerdictAsync;
  let inFlight = 0;

  const precheck = (
    input: Readonly<{
      contentType: string | undefined;
      head?: MgNodeHeadParam;
    }>,
  ): EvaluatePrecheckResult => {
    const mode = resolveHeadMode(input.head, options.softOverlay);
    if (!mode.ok) {
      return {
        ok: false,
        response: { status: 409, body: { error: SOFT_FEED_DISABLED_ERROR } },
      };
    }
    if (
      mode.baseHead !== undefined &&
      options.projection.tip() !== undefined &&
      options.projection.headAt(mode.baseHead) === undefined
    ) {
      return {
        ok: false,
        response: {
          status: 409,
          body: {
            error: `Requested head level '${mode.baseHead}' is not yet available`,
          },
        },
      };
    }
    const mediaType = requestMediaType(input.contentType);
    if (
      mediaType !== V1_SUBMISSION_MEDIA_TYPE &&
      mediaType !== "application/json"
    ) {
      return {
        ok: false,
        response: {
          status: 415,
          body: {
            error: `Content-Type must be ${V1_SUBMISSION_MEDIA_TYPE} or application/json`,
          },
        },
      };
    }
    if (maxConcurrency === 0 || inFlight >= maxConcurrency) {
      return {
        ok: false,
        response: {
          status: 503,
          headers: UNAVAILABLE_HEADERS,
          body: { error: "Transaction evaluation capacity is full" },
        },
      };
    }
    return { ok: true, mediaType, mode };
  };

  const evaluatePrechecked = async (
    mediaType: typeof V1_SUBMISSION_MEDIA_TYPE | "application/json",
    body: Buffer,
    mode: ResolvedHeadMode,
  ): Promise<EvaluateHttpResult> => {
    if (maxConcurrency === 0 || inFlight >= maxConcurrency) {
      return {
        status: 503,
        headers: UNAVAILABLE_HEADERS,
        body: { error: "Transaction evaluation capacity is full" },
      };
    }

    let txCbor: Uint8Array;
    let additionalUtxos: ReadonlyMap<string, Buffer> = new Map();

    if (mediaType === V1_SUBMISSION_MEDIA_TYPE) {
      try {
        txCbor = decodeMidgardProofSubmission(body).transactionCbor;
      } catch {
        return {
          status: 400,
          body: { error: "Invalid canonical V1 submission envelope" },
        };
      }
    } else {
      let parsed: unknown;
      try {
        parsed = JSON.parse(body.toString("utf8")) as unknown;
      } catch {
        return {
          status: 400,
          body: { error: "Request body must be valid JSON." },
        };
      }
      if (
        typeof parsed !== "object" ||
        parsed === null ||
        Array.isArray(parsed)
      ) {
        return {
          status: 400,
          body: { error: "Request body must be a JSON object." },
        };
      }
      const record = parsed as Record<string, unknown>;
      try {
        txCbor = parseHexBytes(record.txCbor, "txCbor");
        additionalUtxos = parseAdditionalUtxos(record.additionalUtxos);
      } catch (error) {
        return {
          status: 400,
          body: {
            error: error instanceof Error ? error.message : "Invalid request",
          },
        };
      }
    }

    inFlight += 1;
    try {
      const result = await Effect.runPromise(
        Effect.either(
          evaluateMidgardTxRedeemers({
            txCbor,
            readState: (outRefHexes) =>
              Effect.tryPromise({
                try: async () => {
                  const missingFromOverlay: string[] = [];
                  const resolved = new Map<string, Buffer>();
                  for (const outRefHex of outRefHexes) {
                    const override = additionalUtxos.get(outRefHex);
                    if (override !== undefined) {
                      resolved.set(outRefHex, override);
                      continue;
                    }
                    if (mode.useSoft && options.softOverlay !== undefined) {
                      if (options.softOverlay.isSpent(outRefHex)) continue;
                      const softOut =
                        options.softOverlay.getProduced(outRefHex);
                      if (softOut !== undefined) {
                        resolved.set(outRefHex, softOut.outputCbor);
                        continue;
                      }
                    }
                    missingFromOverlay.push(outRefHex);
                  }
                  if (missingFromOverlay.length > 0) {
                    const stored = await options.projection.readOutputsMap(
                      missingFromOverlay,
                      mode.baseHead,
                      options.ledgerStore,
                    );
                    for (const [k, v] of stored) resolved.set(k, v);
                  }
                  return resolved;
                },
                catch: (cause) =>
                  cause instanceof Error ? cause : new Error(String(cause)),
              }),
            expectedNetworkId: options.expectedNetworkId,
            limits: MIDGARD_CONSENSUS_PROFILE.limits,
            config: {
              l1SlotConfig: options.l1SlotConfig,
              evaluateCekVerdict,
            },
          }),
        ),
      );
      if (result._tag === "Left") {
        return {
          status: 503,
          headers: UNAVAILABLE_HEADERS,
          body: { error: "Transaction evaluation is unavailable" },
        };
      }
      return {
        status: result.right.kind === "evaluated" ? 200 : 422,
        body: formatEvaluationBody(result.right),
      };
    } finally {
      inFlight -= 1;
    }
  };

  return Object.freeze({
    precheck,
    evaluatePrechecked,
    async evaluateHttpRequest(
      input: Readonly<{
        contentType: string | undefined;
        body: Buffer;
        head?: MgNodeHeadParam;
      }>,
    ): Promise<EvaluateHttpResult> {
      const checked = precheck(input);
      if (!checked.ok) return checked.response;
      return evaluatePrechecked(checked.mediaType, input.body, checked.mode);
    },
  });
};

export type LocalTxEvaluator = ReturnType<typeof createLocalTxEvaluator>;
