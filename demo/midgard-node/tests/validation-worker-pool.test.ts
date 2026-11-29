import { existsSync } from "node:fs";

import { encodeCborBytes } from "@al-ft/midgard-core/codec/cbor";
import { encodeMidgardCekPlutusData } from "@al-ft/midgard-validation/cek-constant";
import { encodeMidgardCekCardanoFlatProgram } from "@al-ft/midgard-validation/cek-program";
import type { MidgardCekVerdictRequest } from "@al-ft/midgard-validation/phase-b";
import {
  Application,
  DataI,
  Lambda,
  UPLCConst,
  UPLCProgram,
  type UPLCTerm,
  UPLCVar,
} from "@al-ft/midgard-validation/uplc";
import { describe, expect, it } from "vitest";

import { ValidationWorkerError } from "../src/services/validation-pool.bundled-worker-exec-argv.js";
import { FixedValidationWorkerPool } from "../src/services/validation-pool.fixed-validation-worker-pool.js";
import type { ValidationJobRequest } from "../src/workers/utils/validation-pool.js";
import { workerEntry } from "./validation-worker-pool.build-adversarial-corpus.js";

/** A Plutus V3 run of `body` over the context `42` within
 * `executionBudget`, or the default budget. */
const cekJob = (
  pool: FixedValidationWorkerPool,
  body: UPLCTerm,
  executionBudget?: MidgardCekVerdictRequest["executionBudget"],
): ValidationJobRequest => {
  const request: MidgardCekVerdictRequest = {
    scriptBytes: encodeCborBytes(
      encodeMidgardCekCardanoFlatProgram(new UPLCProgram([1, 1, 0], body)),
    ),
    scriptLanguage: "PlutusV3",
    contextCbor: encodeMidgardCekPlutusData(new DataI(42n)),
    executionBudget,
    executionIndex: 0n,
    maxSteps: 1_000,
  };
  return { kind: "cek_verdict", jobId: pool.allocateJobId(), request };
};

/** `(lam ctx [(lam _ ()) ctx])`: returns Unit, so the script succeeds. */
const succeeds = new Lambda(
  new Application(new Lambda(UPLCConst.unit), new UPLCVar(0)),
);

/** `(lam ctx [(lam x [x x]) (lam x [x x])])`: never halts, so a run lasts
 * until it exhausts its budget. */
const selfApply = new Lambda(new Application(new UPLCVar(0), new UPLCVar(0)));
const loops = new Lambda(new Application(selfApply, selfApply));

/** A budget a looping run takes about a second to exhaust, well over the
 * test's waits. */
const LONG_RUN = { cpu: 10n ** 12n, memory: 10n ** 15n };

describe("long-lived validation worker pool", () => {
  it("runs real bundled workers and keeps response order", async () => {
    expect(existsSync(workerEntry)).toBe(true);
    const pool = new FixedValidationWorkerPool(2, 8, 30_000, workerEntry);
    try {
      await pool.start();
      const left = cekJob(pool, succeeds);
      const right = cekJob(pool, loops);
      const responses = await Promise.all([
        pool.submit(left),
        pool.submit(right),
      ]);
      expect(responses).toMatchObject([
        {
          kind: "cek_verdict",
          jobId: left.jobId,
          result: { kind: "accepted" },
        },
        {
          kind: "cek_verdict",
          jobId: right.jobId,
          result: { kind: "script_invalid" },
        },
      ]);
      const memory = await pool.workerMemoryStatistics();
      expect(memory).toHaveLength(2);
      expect(new Set(memory.map((sample) => sample.workerIndex)).size).toBe(2);
      expect(new Set(memory.map((sample) => sample.threadId)).size).toBe(2);
      for (const sample of memory) {
        expect(sample.usedHeapBytes).toBeGreaterThan(0);
        expect(sample.externalBytes).toBeGreaterThanOrEqual(0);
        expect(sample.comparableFootprintBytes).toBe(
          sample.usedHeapBytes + sample.externalBytes,
        );
      }
    } finally {
      await pool.close();
    }
  });

  it("fails an in-flight job on worker crash and serves the next job after respawn", async () => {
    const pool = new FixedValidationWorkerPool(1, 4, 30_000, workerEntry);
    try {
      await pool.start();
      const inFlight = pool.submit(cekJob(pool, loops, LONG_RUN));
      await pool.terminateWorker(0);
      await expect(inFlight).rejects.toBeInstanceOf(ValidationWorkerError);

      const afterRespawn = await pool.submit(cekJob(pool, succeeds));
      expect(afterRespawn).toMatchObject({
        kind: "cek_verdict",
        result: { kind: "accepted" },
      });
    } finally {
      await pool.close();
    }
  });

  it("blocks enqueue beyond the bounded queue until capacity returns", async () => {
    const pool = new FixedValidationWorkerPool(1, 1, 30_000, workerEntry);
    try {
      await pool.start();
      const first = pool.submit(cekJob(pool, loops, LONG_RUN));
      const second = pool.submit(cekJob(pool, succeeds));
      let thirdResolved = false;
      const third = pool.submit(cekJob(pool, succeeds)).then((value) => {
        thirdResolved = true;
        return value;
      });
      await new Promise((resolveWait) => setTimeout(resolveWait, 5));
      expect(pool.stats().queueDepth).toBe(1);
      expect(thirdResolved).toBe(false);
      await Promise.all([first, second, third]);
    } finally {
      await pool.close();
    }
  });

  it("terminates a worker whose job exceeds its timeout", async () => {
    const pool = new FixedValidationWorkerPool(1, 4, 1, workerEntry);
    try {
      await expect(pool.start()).rejects.toBeInstanceOf(ValidationWorkerError);
      expect(pool.isClosed()).toBe(true);
      expect(pool.stats()).toStrictEqual({
        busyWorkers: 0,
        queueDepth: 0,
        oldestInFlightAgeMs: 0,
        liveWorkers: 0,
        restartingWorkers: 0,
      });
    } finally {
      await pool.close();
    }
  });
});
