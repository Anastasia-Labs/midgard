import { parentPort } from "node:worker_threads";

import { Effect } from "effect";

import {
  settlementProgram,
  settlementWorkerLayer,
} from "../services/settlement.worker-program.js";
import { runSettlementWorker } from "./settlement.run-settlement-worker.js";

if (parentPort !== null) {
  const port = parentPort;
  void runSettlementWorker(
    port,
    settlementProgram((health) => port.postMessage(health)).pipe(
      Effect.provide(settlementWorkerLayer),
    ),
  );
}
