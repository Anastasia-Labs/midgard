/**
 * Stateless per-L2-transaction validation executed in parallel across worker
 * threads during `replayBlockEvents` (and in-process for small blocks).
 *
 * Runs canonical CBOR decode, consensus profile limits, committed source-value
 * verification, full Phase A validation (including libsodium Ed25519 signature
 * checks), and validation descriptor canonical decode + verdict check.
 */
import {
  findLedgerSignatureVerifierUnavailable,
  validateMidgardConsensusTx,
} from "@al-ft/midgard-core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { decodeMidgardSubmittedNativeTxFromCanonicalCbor } from "@al-ft/midgard-validation/ledger-tx/codec";
import { validatePhaseASingleDecoded } from "@al-ft/midgard-validation/phase-a";
import type {
  PhaseAValidatedTx,
  QueuedTx,
} from "@al-ft/midgard-validation/types";

import { encodeValidatedTransactionRootValue } from "./block-replay.encoding.js";
import {
  blockFault,
  isBlockReplayFault,
  isReplayLocalFault,
  ReplayLocalFault,
} from "./block-replay.faults.js";

export type StatelessL2BlockParams = Readonly<{
  expectedNetworkId: bigint;
  minFeeA: bigint;
  minFeeB: bigint;
  blockTimeMs: number;
}>;

export type StatelessL2TxItem = Readonly<{
  stepIndex: number;
  sourceKeyHex: string;
  sourceValueHex: string;
  preimageHex: string;
  descriptorHex: string | undefined;
}>;

export type StatelessL2Success = Readonly<{
  ok: true;
  stepIndex: number;
  fee: bigint;
  phaseA: PhaseAValidatedTx;
}>;

export type StatelessL2Failure = Readonly<{
  ok: false;
  stepIndex: number;
  kind: "blockFault" | "localHeld" | "error";
  message: string;
}>;

export type StatelessL2Result = StatelessL2Success | StatelessL2Failure;

/**
 * Validates one L2 transaction's stateless checks (decode, consensus profile,
 * committed source leaf, Phase A + Ed25519, and descriptor verdict).
 * Never throws; classifies every failure identically to sequential replay.
 */
export const validateStatelessL2Tx = (
  item: StatelessL2TxItem,
  params: StatelessL2BlockParams,
): StatelessL2Result => {
  try {
    const cbor = Buffer.from(item.preimageHex, "hex");
    const decoded = decodeMidgardSubmittedNativeTxFromCanonicalCbor(cbor);
    const violation = validateMidgardConsensusTx(
      decoded.nativeTx,
      cbor.length,
      {
        outputs: decoded.submittedTx.ledgerTx.outputs,
        outputCbors: decoded.submittedTx.outputCbors,
        scriptsValidated: true,
      },
    );
    if (violation !== null) {
      return {
        ok: false,
        stepIndex: item.stepIndex,
        kind: "error",
        message: `Refusing transaction outside the exact canonical V1 consensus profile: ${violation.code} ${violation.featureId} ${violation.detail}`,
      };
    }
    const txId = decoded.submittedTx.ledgerTx.txId;
    if (
      encodeValidatedTransactionRootValue(decoded.nativeTx, txId).toString(
        "hex",
      ) !== item.sourceValueHex
    ) {
      return {
        ok: false,
        stepIndex: item.stepIndex,
        kind: "blockFault",
        message: "foreign transaction preimage source mismatch",
      };
    }
    const queued: QueuedTx = {
      sourceKind: "normal",
      txId,
      txCbor: cbor,
      arrivalSeq: 0n,
      createdAt: new Date(params.blockTimeMs),
    };
    const phaseA = validatePhaseASingleDecoded(
      queued,
      decoded,
      {
        expectedNetworkId: params.expectedNetworkId,
        minFeeA: params.minFeeA,
        minFeeB: params.minFeeB,
      },
      { skipConsensusCheck: true },
    );
    if (txId.toString("hex") !== item.sourceKeyHex) {
      return {
        ok: false,
        stepIndex: item.stepIndex,
        kind: "blockFault",
        message:
          "foreign normal transaction source key differs from canonical transaction id",
      };
    }
    if ("code" in phaseA) {
      return {
        ok: false,
        stepIndex: item.stepIndex,
        kind: "blockFault",
        message: "foreign normal transaction was rejected by replay",
      };
    }
    if (item.descriptorHex === undefined) {
      return {
        ok: false,
        stepIndex: item.stepIndex,
        kind: "blockFault",
        message: "foreign event lacks its validation descriptor",
      };
    }
    const verdict = SDKDa.decodeCanonicalValidationTraceDescriptorData(
      item.descriptorHex,
    ).verdict;
    if (verdict !== "accepted") {
      return {
        ok: false,
        stepIndex: item.stepIndex,
        kind: "blockFault",
        message:
          "foreign validation descriptor verdict differs from the replayed verdict",
      };
    }
    return {
      ok: true,
      stepIndex: item.stepIndex,
      fee: decoded.nativeTx.body.fee,
      phaseA,
    };
  } catch (cause) {
    if (isBlockReplayFault(cause)) {
      return {
        ok: false,
        stepIndex: item.stepIndex,
        kind: "blockFault",
        message: cause.message,
      };
    }
    if (
      isReplayLocalFault(cause) ||
      findLedgerSignatureVerifierUnavailable(cause) !== undefined
    ) {
      return {
        ok: false,
        stepIndex: item.stepIndex,
        kind: "localHeld",
        message:
          cause instanceof Error
            ? `event replay failed locally: ${cause.message}`
            : `event replay failed locally: ${String(cause)}`,
      };
    }
    return {
      ok: false,
      stepIndex: item.stepIndex,
      kind: "error",
      message: cause instanceof Error ? cause.message : String(cause),
    };
  }
};

/** Throws the exact replay error represented by a `StatelessL2Failure`. */
export const throwStatelessL2Fault = (failure: StatelessL2Failure): never => {
  if (failure.kind === "blockFault") throw blockFault(failure.message);
  if (failure.kind === "localHeld") {
    throw new ReplayLocalFault({
      message: failure.message,
      cause: new Error(failure.message),
      held: true,
    });
  }
  throw new Error(failure.message);
};

/**
 * Restores Node `Buffer` prototypes on structured-cloned `Uint8Array` views
 * received from a `worker_threads` message without copying backing memory.
 */
export const rehydrateBuffers = <T>(value: T): T => {
  if (value === null || typeof value !== "object") return value;
  if (value instanceof Uint8Array) {
    return (Buffer.isBuffer(value)
      ? value
      : Buffer.from(
          value.buffer,
          value.byteOffset,
          value.byteLength,
        )) as unknown as T;
  }
  if (value instanceof Date) return value;
  if (Array.isArray(value)) {
    for (let index = 0; index < value.length; index += 1) {
      value[index] = rehydrateBuffers(value[index]);
    }
    return value;
  }
  if (value instanceof Map) {
    for (const [key, entry] of value) {
      const next = rehydrateBuffers(entry);
      if (next !== entry) value.set(key, next);
    }
    return value;
  }
  const record = value as Record<string, unknown>;
  for (const key of Object.keys(record)) {
    const next = rehydrateBuffers(record[key]);
    if (next !== record[key]) record[key] = next;
  }
  return value;
};
