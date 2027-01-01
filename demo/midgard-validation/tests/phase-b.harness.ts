import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { Effect, Either } from "effect";
import { expect } from "vitest";

import { RejectCodes, runPhaseBValidationWithPatch } from "../src/index.js";
import type { PhaseBResultWithPatch } from "../src/phase-b.js";
import type { PhaseBConfig, RejectCode, RejectedTx } from "../src/types.js";

export const phaseBConfig: PhaseBConfig = {
  l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
  nowCardanoSlotNo: 100n,
  bucketConcurrency: 1,
};

export const scriptBudgetPhaseBConfig: PhaseBConfig = {
  ...phaseBConfig,
  enforceScriptBudget: true,
};

export const runPhaseB = (
  candidates: Parameters<typeof runPhaseBValidationWithPatch>[0],
  preState: Parameters<typeof runPhaseBValidationWithPatch>[1],
  config = phaseBConfig,
) =>
  Effect.runPromise(runPhaseBValidationWithPatch(candidates, preState, config));

export const preState = (
  entries: readonly (readonly [outRef: Buffer, output: Buffer])[],
) =>
  new Map(entries.map(([outRef, output]) => [outRef.toString("hex"), output]));

export const expectSinglePhaseBRejection = (
  result: PhaseBResultWithPatch,
  expectedCode: RejectCode,
): RejectedTx => {
  expect(result.accepted).toHaveLength(0);
  expect(result.rejected).toHaveLength(1);
  expect(result.rejected[0].code).toBe(expectedCode);
  return result.rejected[0];
};

export const expectScriptRejected = (
  result: Either.Either<PhaseBResultWithPatch, unknown>,
) => {
  expect(Either.isRight(result)).toBe(true);
  if (Either.isLeft(result)) return;
  expect(result.right.accepted).toStrictEqual([]);
  expect(result.right.rejected.map((rejected) => rejected.code)).toStrictEqual([
    RejectCodes.PlutusScriptInvalid,
  ]);
};

export const expectAccepted = (
  result: Either.Either<PhaseBResultWithPatch, unknown>,
) => {
  expect(Either.isRight(result)).toBe(true);
  if (Either.isLeft(result)) return;
  expect(result.right.rejected).toStrictEqual([]);
  expect(result.right.accepted).toHaveLength(1);
};
