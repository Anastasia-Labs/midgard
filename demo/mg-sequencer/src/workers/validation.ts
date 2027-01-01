import { parentPort } from "node:worker_threads";

import { evaluateMidgardCekVerdict } from "@al-ft/midgard-validation/phase-b";

import type {
  ValidationJobRequest,
  ValidationWorkerResponse,
} from "./utils/validation-pool.js";

const port = parentPort;
if (port === null) {
  throw new Error("validation worker requires a parent port");
}

const respond = (request: ValidationJobRequest): ValidationWorkerResponse => {
  if (request.kind === "ready") return { kind: "ready", jobId: request.jobId };
  try {
    return {
      kind: "cek_verdict",
      jobId: request.jobId,
      result: evaluateMidgardCekVerdict(request.request),
    };
  } catch (error) {
    return {
      kind: "job_failed",
      jobId: request.jobId,
      error:
        error instanceof Error ? (error.stack ?? error.message) : String(error),
    };
  }
};

port.on("message", (request: ValidationJobRequest) => {
  port.postMessage(respond(request));
});
