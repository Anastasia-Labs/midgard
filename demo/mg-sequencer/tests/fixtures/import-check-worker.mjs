// A validation worker for the import checker's tests. It answers the pool's
// readiness job like the production worker and handles each
// `cek_verdict` job by its context (`request.contextCbor`, hex), else by
// `workerData.mode`:
// - a context in `rejectContexts` is rejected, one in `acceptContexts`
//   accepted, one in `slowContexts` accepted after `slowMs` of busy work, one
//   in `overBudgetContexts` accepted with more cpu than any run may declare,
//   and one in `crashContexts` makes the worker throw;
// - "hang": never answers;
// - "crash": the worker throws;
// - "crash-even": the 1st, 3rd, 5th... job across all instances throws, every
//   other one is accepted;
// - "accept": accepted.
// With `workerData.faults`, "hang" and "crash" apply to the first `faults`
// jobs across all instances only; later jobs are accepted.
// `workerData.log` (an Int32Array over a SharedArrayBuffer) records, after a
// counter at index 0, the thread id of each `cek_verdict` job decided by
// `mode`. `workerData.startDelayMs` delays the worker's start by busy-waiting.
// With `workerData.startsAllowed`, only that many readiness jobs across all
// instances (counted in `workerData.starts`) are answered; every later one
// throws, as a replacement worker that cannot start.
import { parentPort, threadId, workerData } from "node:worker_threads";

const {
  mode,
  log,
  faults,
  startDelayMs = 0,
  slowMs = 0,
  rejectContexts = [],
  acceptContexts = [],
  slowContexts = [],
  overBudgetContexts = [],
  crashContexts = [],
  starts,
  startsAllowed,
} = workerData;
const busy = (ms) => {
  const startedAt = Date.now();
  while (Date.now() - startedAt < ms) {
    // Busy, as a worker loading its evaluator or running a script.
  }
};
busy(startDelayMs);

const answer = (jobId, result) =>
  parentPort.postMessage({ kind: "cek_verdict", jobId, result });
const accepted = { kind: "accepted", budget: { cpu: 0n, memory: 0n } };

parentPort.on("message", (request) => {
  if (request.kind === "ready") {
    if (
      startsAllowed !== undefined &&
      Atomics.add(starts, 0, 1) >= startsAllowed
    )
      throw new Error("injected start failure");
    parentPort.postMessage({ kind: "ready", jobId: request.jobId });
    return;
  }
  const context = Buffer.from(request.request.contextCbor).toString("hex");
  if (rejectContexts.includes(context))
    return answer(request.jobId, {
      kind: "script_invalid",
      detail: "injected rejection",
    });
  if (acceptContexts.includes(context)) return answer(request.jobId, accepted);
  if (overBudgetContexts.includes(context))
    return answer(request.jobId, {
      kind: "accepted",
      budget: { cpu: 10n ** 12n, memory: 0n },
    });
  if (crashContexts.includes(context)) throw new Error("injected worker fault");
  if (slowContexts.includes(context)) {
    busy(slowMs);
    return answer(request.jobId, accepted);
  }
  const order = Atomics.add(log, 0, 1);
  Atomics.store(log, order + 1, threadId);
  const faulting = faults === undefined || order < faults;
  if (mode === "hang" && faulting) {
    for (;;) {
      // Never answers.
    }
  }
  if (
    (mode === "crash" && faulting) ||
    (mode === "crash-even" && order % 2 === 0)
  )
    throw new Error("injected worker fault");
  answer(request.jobId, accepted);
});
