/** Per-pass output checks. A produced output becomes a resolved one when
 * another transaction in the same block spends it. */
import { parentPort, workerData } from "node:worker_threads";

import { acceptsOutput, type OrdinaryOutput } from "./ordinary-output-check.js";

if (!parentPort)
  throw new Error("ordinary proof worker requires a parent port");
const outputs: readonly OrdinaryOutput[] = workerData;
let checked = 0;
for (const output of outputs) {
  if (!acceptsOutput(output)) break;
  checked++;
}
parentPort.postMessage(checked);
