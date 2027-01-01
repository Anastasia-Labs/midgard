import type { MidgardCekVerdictRequest } from "@al-ft/midgard-validation/phase-b";
import type { LocalScriptEvalResult } from "@al-ft/midgard-validation/types";

/** Answered once the worker has loaded and takes jobs: the pool's start and
 * a respawned worker's warm-up. */
export type ReadyJobRequest = {
  readonly kind: "ready";
  readonly jobId: number;
};

/** One Phase B script run in verdict mode. */
export type CekVerdictJobRequest = {
  readonly kind: "cek_verdict";
  readonly jobId: number;
  readonly request: MidgardCekVerdictRequest;
};

export type ValidationJobRequest = ReadyJobRequest | CekVerdictJobRequest;

export type ReadyJobResponse = {
  readonly kind: "ready";
  readonly jobId: number;
};

export type WorkerFailure = {
  readonly kind: "job_failed";
  readonly jobId: number;
  readonly error: string;
};

export type CekVerdictJobResponse = {
  readonly kind: "cek_verdict";
  readonly jobId: number;
  readonly result: LocalScriptEvalResult;
};

export type ValidationWorkerResponse =
  | ReadyJobResponse
  | CekVerdictJobResponse
  | WorkerFailure;
