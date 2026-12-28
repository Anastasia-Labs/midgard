import {
  ledgerEd25519SignatureReady,
  LedgerSignatureVerifierUnavailableError,
} from "@al-ft/midgard-core";
import { decodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { validateMidgardConsensusTx } from "@al-ft/midgard-core/consensus-validation";
import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import { decodeMidgardSubmittedNativeTxFromCanonicalCbor } from "@al-ft/midgard-validation/ledger-tx/codec";
import {
  checkBatchStatelessAsync as checkBatchStatelessNativeAsync,
  hasNativeBatchValidator,
} from "@al-ft/midgard-validation/native-validator";
import { validatePhaseASingleDecoded } from "@al-ft/midgard-validation/phase-a";
import { RejectCodes } from "@al-ft/midgard-validation/types";

/**
 * Matches `mg-sequencer`'s `SUBMIT_EXPIRY_CLOCK_MARGIN_MS` so edge pre-check
 * never rejects a transaction inside the sequencer's clock-skew margin.
 */
export const EDGE_PRECHECK_EXPIRY_CLOCK_MARGIN_MS = 60_000;
const SIGNATURE_UNAVAILABLE_RETRY_AFTER = "5";

export type EdgePreCheckTxVerdict =
  | Readonly<{ ok: true }>
  | Readonly<{
      ok: false;
      status: 400 | 413 | 503;
      reason: string;
      body: Readonly<Record<string, unknown>>;
      retryAfter?: string;
    }>;

export type EdgePreCheckEnvelopeVerdict =
  | Readonly<{ ok: true; txCbor: Buffer }>
  | Extract<EdgePreCheckTxVerdict, { readonly ok: false }>;

export type EdgeStatelessPreCheckBatchFn = (
  txs: readonly Uint8Array[],
) => Promise<readonly EdgePreCheckTxVerdict[]>;

/**
 * Pluggable stateless pre-check seam for `mg-node` edge ingress.
 * Batch-oriented so native Rust batch verifiers (e.g. `checkBatchStatelessAsync`)
 * plug straight into `createMgNodeHttpServer` with zero glue changes.
 */
export type EdgeStatelessPreCheck = Readonly<{
  checkBatchStatelessAsync: EdgeStatelessPreCheckBatchFn;
  checkSubmissionEnvelopeAsync(
    envelopeBody: Uint8Array,
  ): Promise<EdgePreCheckEnvelopeVerdict>;
}>;

export type EdgeStatelessPreCheckConfig = Readonly<{
  expectedNetworkId: bigint;
  protocolFees: () => Promise<import("@al-ft/midgard-sdk/core").ProtocolFees>;
  maxSubmitTxCborBytes: number;
  l1SlotConfig: L1SlotConfig;
  nowMs?: () => number;
}>;

/** The L1 slot at a wall-clock time. */
export const wallSlotAt = (slotConfig: L1SlotConfig, unixMs: number): number =>
  slotConfig.zeroSlot +
  Math.floor((unixMs - slotConfig.zeroTime) / slotConfig.slotLength);

/**
 * Wraps any batch stateless verifier (`checkBatchStatelessAsync`) with V1
 * submission envelope decoding for single `POST /submit` requests.
 */
export const wrapBatchStatelessPreCheck = (
  checkBatchStatelessAsync: EdgeStatelessPreCheckBatchFn,
): EdgeStatelessPreCheck =>
  Object.freeze({
    checkBatchStatelessAsync,
    async checkSubmissionEnvelopeAsync(
      envelopeBody: Uint8Array,
    ): Promise<EdgePreCheckEnvelopeVerdict> {
      let txCbor: Buffer;
      try {
        txCbor = decodeMidgardProofSubmission(envelopeBody).transactionCbor;
      } catch {
        return {
          ok: false,
          status: 400,
          reason: "malformed_envelope",
          body: { error: "Invalid canonical V1 submission envelope" },
        };
      }
      const [verdict] = await checkBatchStatelessAsync([txCbor]);
      if (verdict === undefined) {
        return {
          ok: false,
          status: 503,
          reason: "edge_precheck_unavailable",
          body: { error: "Edge stateless pre-check returned no verdict" },
          retryAfter: SIGNATURE_UNAVAILABLE_RETRY_AFTER,
        };
      }
      return verdict.ok ? { ok: true, txCbor } : verdict;
    },
  });

/**
 * Default edge stateless pre-check using `@al-ft/midgard-core` and
 * `@al-ft/midgard-validation` primitives: enforces canonical CBOR, size/shape
 * consensus limits, network id, Ed25519 signatures, static min-fee floor, and
 * wall-clock expiry margin so spam is shed 100% at the edge.
 */
export const createDefaultEdgeStatelessPreCheck = (
  config: EdgeStatelessPreCheckConfig,
): EdgeStatelessPreCheck => {
  const maxTxBytes = Math.min(
    config.maxSubmitTxCborBytes,
    MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
  );
  const nowMs = config.nowMs ?? Date.now;
  let verifierReady = false;

  const checkExpiryVerdict = (
    validityIntervalEnd: bigint | undefined,
    pastSlot: number,
  ): EdgePreCheckTxVerdict => {
    if (
      validityIntervalEnd !== undefined &&
      BigInt(pastSlot) >= validityIntervalEnd
    ) {
      return {
        ok: false,
        status: 400,
        reason: RejectCodes.ValidityIntervalMismatch,
        body: {
          error: RejectCodes.ValidityIntervalMismatch,
          detail: `${pastSlot.toString()} >= ${validityIntervalEnd.toString()}`,
        },
      };
    }
    return { ok: true };
  };

  const checkBounds = (
    txBytes: Uint8Array,
  ): Extract<EdgePreCheckTxVerdict, { readonly ok: false }> | undefined => {
    if (txBytes.byteLength === 0) {
      return {
        ok: false,
        status: 400,
        reason: "invalid_canonical_tx",
        body: { error: "Invalid canonical transaction CBOR payload" },
      };
    }
    if (txBytes.byteLength > maxTxBytes) {
      return {
        ok: false,
        status: 413,
        reason: "tx_too_large",
        body: {
          error: `Canonical transaction CBOR exceeds max size (${txBytes.byteLength.toString()} > ${maxTxBytes.toString()})`,
        },
      };
    }
    return undefined;
  };

  const checkOneJs = (
    txBytes: Uint8Array,
    currentMs: number,
    pastSlot: number,
    fees: import("@al-ft/midgard-sdk/core").ProtocolFees,
  ): EdgePreCheckTxVerdict => {
    const boundsError = checkBounds(txBytes);
    if (boundsError !== undefined) return boundsError;
    let decoded: ReturnType<
      typeof decodeMidgardSubmittedNativeTxFromCanonicalCbor
    >;
    try {
      decoded = decodeMidgardSubmittedNativeTxFromCanonicalCbor(txBytes);
    } catch {
      return {
        ok: false,
        status: 400,
        reason: "invalid_canonical_tx",
        body: { error: "Invalid canonical transaction CBOR payload" },
      };
    }
    const violation = validateMidgardConsensusTx(
      decoded.nativeTx,
      txBytes.byteLength,
      {
        outputs: decoded.submittedTx.ledgerTx.outputs,
        outputCbors: decoded.submittedTx.outputCbors,
        scriptsValidated: true,
      },
    );
    if (violation !== null) {
      return {
        ok: false,
        status: 400,
        reason: "consensus_violation",
        body: {
          error: violation.code,
          feature: violation.featureId,
          detail: violation.detail,
        },
      };
    }
    const { ledgerTx, txCbor } = decoded.submittedTx;
    let verdict: ReturnType<typeof validatePhaseASingleDecoded>;
    try {
      verdict = validatePhaseASingleDecoded(
        {
          txId: ledgerTx.txId,
          txCbor,
          arrivalSeq: 0n,
          createdAt: new Date(currentMs),
        },
        decoded,
        {
          expectedNetworkId: config.expectedNetworkId,
          minFeeA: fees.minFeeA,
          minFeeB: fees.minFeeB,
        },
        { skipConsensusCheck: true },
      );
    } catch (cause) {
      if (!(cause instanceof LedgerSignatureVerifierUnavailableError)) {
        throw cause;
      }
      return {
        ok: false,
        status: 503,
        reason: "signature_verifier_unavailable",
        body: { error: "Signature verification is unavailable" },
        retryAfter: SIGNATURE_UNAVAILABLE_RETRY_AFTER,
      };
    }
    if ("code" in verdict) {
      return {
        ok: false,
        status: 400,
        reason: verdict.code,
        body:
          verdict.detail === null
            ? { error: verdict.code }
            : { error: verdict.code, detail: verdict.detail },
      };
    }
    return checkExpiryVerdict(ledgerTx.validityIntervalEnd, pastSlot);
  };

  return wrapBatchStatelessPreCheck(async (txs) => {
    if (txs.length === 0) return [];
    const fees = await config.protocolFees();
    const currentMs = nowMs();
    const pastSlot = wallSlotAt(
      config.l1SlotConfig,
      currentMs - EDGE_PRECHECK_EXPIRY_CLOCK_MARGIN_MS,
    );
    if (hasNativeBatchValidator()) {
      const verdicts = new Array<EdgePreCheckTxVerdict>(txs.length);
      const nativeIndices: number[] = [];
      const nativeInputs: { readonly txCbor: Uint8Array }[] = [];
      for (let i = 0; i < txs.length; i += 1) {
        const tx = txs[i]!;
        const boundsError = checkBounds(tx);
        if (boundsError !== undefined) {
          verdicts[i] = boundsError;
        } else {
          nativeIndices.push(i);
          nativeInputs.push({ txCbor: tx });
        }
      }
      if (nativeInputs.length > 0) {
        const nativeResults = await checkBatchStatelessNativeAsync(
          nativeInputs,
          {
            expectedNetworkId: config.expectedNetworkId,
            minFeeA: fees.minFeeA,
            minFeeB: fees.minFeeB,
            includeOutrefs: false,
          },
        );
        for (let k = 0; k < nativeIndices.length; k += 1) {
          const idx = nativeIndices[k]!;
          const res = nativeResults[k];
          if (res === undefined) {
            verdicts[idx] = {
              ok: false,
              status: 503,
              reason: "edge_precheck_unavailable",
              body: { error: "Edge stateless pre-check returned no verdict" },
              retryAfter: SIGNATURE_UNAVAILABLE_RETRY_AFTER,
            };
          } else if (!res.ok) {
            verdicts[idx] = {
              ok: false,
              status: 400,
              reason: res.rejection.code,
              body:
                res.rejection.detail === null
                  ? { error: res.rejection.code }
                  : { error: res.rejection.code, detail: res.rejection.detail },
            };
          } else {
            verdicts[idx] = checkExpiryVerdict(
              res.validityIntervalEnd,
              pastSlot,
            );
          }
        }
      }
      return verdicts;
    }
    if (!verifierReady) {
      try {
        await ledgerEd25519SignatureReady();
        verifierReady = true;
      } catch (cause) {
        if (!(cause instanceof LedgerSignatureVerifierUnavailableError)) {
          throw cause;
        }
        return txs.map(() => ({
          ok: false,
          status: 503,
          reason: "signature_verifier_unavailable",
          body: { error: "Signature verification is unavailable" },
          retryAfter: SIGNATURE_UNAVAILABLE_RETRY_AFTER,
        }));
      }
    }
    return txs.map((tx) => checkOneJs(tx, currentMs, pastSlot, fees));
  });
};
