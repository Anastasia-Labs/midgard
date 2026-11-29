import { writeFileSync } from "node:fs";
import { parentPort, threadId } from "node:worker_threads";

// The validation worker, with the way it answers its readiness job set by
// the test. `ready` is the worker as the node runs it (the built
// `dist/validation.js`). The others take the job in its place: `never` never
// answers; `crash` throws an error it does not handle (`crash-once`: in the
// first worker only, the later ones being `ready`); `out-of-memory`
// allocates until the heap limit the test gives it. `load` imports a module
// that is not there.
const mode = process.env.MIDGARD_TEST_WORKER_READINESS_MODE;
const marker = process.env.MIDGARD_TEST_WORKER_READINESS_MARKER;
if (
  !["never", "ready", "crash", "crash-once", "out-of-memory", "load"].includes(
    mode,
  ) ||
  !marker
) {
  throw new Error("the worker readiness test sets its mode and marker");
}
if (mode === "load") {
  await import("./listen-startup.validation-worker-readiness.absent.mjs");
}
const firstWorker = () => {
  try {
    writeFileSync(`${marker}.first`, String(threadId), { flag: "wx" });
    return true;
  } catch {
    return false;
  }
};
const answer = (() => {
  if (mode === "never")
    return () => {
      for (;;) {
        // Never answers.
      }
    };
  if (mode === "crash" || (mode === "crash-once" && firstWorker()))
    return () => {
      throw new Error("injected worker crash");
    };
  if (mode === "out-of-memory")
    return () => {
      const held = [];
      for (;;) held.push(new Array(1_000_000).fill(held.length));
    };
  return undefined;
})();
if (answer === undefined) await import("../dist/validation.js");
else parentPort.once("message", answer);
