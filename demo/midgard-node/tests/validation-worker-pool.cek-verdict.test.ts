import { encodeCborBytes } from "@al-ft/midgard-core/codec/cbor";
import { encodeMidgardCekPlutusData } from "@al-ft/midgard-validation/cek-constant";
import { encodeMidgardCekCardanoFlatProgram } from "@al-ft/midgard-validation/cek-program";
import {
  evaluateMidgardCekVerdict,
  type MidgardCekVerdictRequest,
} from "@al-ft/midgard-validation/phase-b";
import {
  Application,
  DataI,
  ErrorUPLC,
  Lambda,
  UPLCConst,
  UPLCProgram,
  type UPLCTerm,
  UPLCVar,
} from "@al-ft/midgard-validation/uplc";
import { describe, expect, it } from "vitest";

import { FixedValidationWorkerPool } from "../src/services/validation-pool.fixed-validation-worker-pool.js";
import {
  init,
  workerEntry,
} from "./validation-worker-pool.build-adversarial-corpus.js";

const request = (
  body: UPLCTerm,
  executionBudget?: { readonly cpu: bigint; readonly memory: bigint },
): MidgardCekVerdictRequest => {
  const scriptBytes = encodeCborBytes(
    encodeMidgardCekCardanoFlatProgram(new UPLCProgram([1, 1, 0], body)),
  );
  return {
    scriptBytes,
    scriptLanguage: "PlutusV3",
    contextCbor: encodeMidgardCekPlutusData(new DataI(42n)),
    executionBudget,
    executionIndex: 0n,
    maxSteps: 1_000,
  };
};

const withCause = (
  result: ReturnType<typeof evaluateMidgardCekVerdict>,
): ReturnType<typeof evaluateMidgardCekVerdict> & {
  readonly cause?: unknown;
} => result;

const causeMessage = (cause: unknown): string | undefined =>
  cause instanceof Error ? cause.message : undefined;

/** `(lam ctx [(lam _ ()) ctx])`: a Plutus V3 script must return Unit. */
const unitProgram = () =>
  new Lambda(new Application(new Lambda(UPLCConst.unit), new UPLCVar(0)));

const REQUESTS = {
  success: request(unitProgram()),
  halt_error: request(new Lambda(new ErrorUPLC())),
  budget_stop: request(new Lambda(UPLCConst.unit), { cpu: 1n, memory: 1n }),
  malformed: {
    ...request(new Lambda(UPLCConst.unit)),
    scriptBytes: new Uint8Array([0xde, 0xad]),
  },
};

describe("validation pool CEK verdicts (import-check worker handler)", () => {
  it("computes on a worker exactly the verdict Phase B computes in process", async () => {
    const pool = new FixedValidationWorkerPool(2, 8, 30_000, workerEntry, init);
    try {
      await pool.start();
      const kinds = [];
      for (const [label, cekRequest] of Object.entries(REQUESTS)) {
        const response = await pool.submit({
          kind: "cek_verdict",
          jobId: pool.allocateJobId(),
          request: cekRequest,
        });
        expect(response.kind, label).toBe("cek_verdict");
        if (response.kind !== "cek_verdict") continue;
        // A cause crosses the worker boundary by structured clone: its message
        // and built-in error class survive, its own fields do not.
        const { cause: workerCause, ...workerVerdict } = withCause(
          response.result,
        );
        const { cause: localCause, ...localVerdict } = withCause(
          evaluateMidgardCekVerdict(cekRequest),
        );
        expect(workerVerdict, label).toEqual(localVerdict);
        expect(causeMessage(workerCause), label).toBe(causeMessage(localCause));
        kinds.push(response.result.kind);
      }
      expect(kinds).toEqual([
        "accepted",
        "script_invalid",
        "script_invalid",
        "indeterminate",
      ]);
    } finally {
      await pool.close();
    }
  });
});
