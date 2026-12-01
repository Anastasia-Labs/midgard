import { parentPort, threadId, workerData } from "node:worker_threads";

import {
  findLedgerSignatureVerifierUnavailable,
  ledgerEd25519SignatureReady,
} from "@al-ft/midgard-core";
import { validatePhaseASingle } from "@al-ft/midgard-validation/phase-a";
import { evaluateMidgardCekVerdict } from "@al-ft/midgard-validation/phase-b";
import { phaseAAddressCacheStats } from "@al-ft/midgard-validation/validation-candidate";
import { serializePhaseACandidate } from "@al-ft/midgard-validation/wire";

import type {
  PhaseAJobRequest,
  ValidationJobRequest,
  ValidationWorkerInit,
  ValidationWorkerResponse,
} from "./utils/validation-pool.js";

const port = parentPort;
if (port === null) {
  throw new Error("validation worker requires a parent port");
}

const init = workerData as ValidationWorkerInit;

const runPhaseA = (
  request: PhaseAJobRequest,
  transfer: ArrayBuffer[],
): ValidationWorkerResponse => {
  const results = request.txs.map((descriptor) => {
    const queued = {
      txId: Buffer.from(request.arena, descriptor.txIdOffset, 32),
      txCbor: Buffer.from(
        request.arena,
        descriptor.cborOffset,
        descriptor.cborLength,
      ),
      arrivalSeq: descriptor.arrivalSeq,
      createdAt: new Date(descriptor.createdAtMs),
    };
    const result = validatePhaseASingle(queued, {
      ...init.config,
      concurrency: 1,
    });
    if ("ledgerTx" in result) {
      const candidate = serializePhaseACandidate(result);
      transfer.push(candidate.arena);
      return { ok: true as const, candidate };
    }
    return {
      ok: false as const,
      txId: new Uint8Array(result.txId),
      code: result.code,
      detail: result.detail,
    };
  });
  return {
    kind: "phase_a",
    jobId: request.jobId,
    workerThreadId: threadId,
    addressCache: phaseAAddressCacheStats(),
    results,
  };
};

const failed = (jobId: number, error: unknown): ValidationWorkerResponse => ({
  kind: "job_failed",
  jobId,
  error:
    error instanceof Error ? (error.stack ?? error.message) : String(error),
  ...(findLedgerSignatureVerifierUnavailable(error) === undefined
    ? {}
    : { localFault: "verifier_unavailable" as const }),
});

const respond = (
  request: ValidationJobRequest,
): {
  readonly response: ValidationWorkerResponse;
  readonly transfer: ArrayBuffer[];
} => {
  const transfer: ArrayBuffer[] = [];
  try {
    return {
      response:
        request.kind === "cek_verdict"
          ? {
              kind: "cek_verdict",
              jobId: request.jobId,
              result: evaluateMidgardCekVerdict(request.request),
            }
          : runPhaseA(request, transfer),
      transfer,
    };
  } catch (error) {
    return { response: failed(request.jobId, error), transfer: [] };
  }
};

// Witness signatures are verified by libsodium, which initialises
// asynchronously: Phase A jobs wait for it, while Plutus CEK verdict jobs do
// not use libsodium and run immediately on arrival.
port.on("message", (request: ValidationJobRequest) => {
  if (request.kind === "cek_verdict") {
    const { response } = respond(request);
    port.postMessage(response);
    return;
  }
  void ledgerEd25519SignatureReady().then(
    () => {
      const { response, transfer } = respond(request);
      port.postMessage(response, transfer);
    },
    (error: unknown) => port.postMessage(failed(request.jobId, error)),
  );
});
