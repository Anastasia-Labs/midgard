import { Effect } from "effect";
import { expect } from "vitest";

import { runPhaseAValidation } from "../src/index.js";
import type {
  PhaseAValidatedTx,
  RejectCode,
  RejectedTx,
} from "../src/types.js";
import {
  makeNativeTx,
  makeQueued,
  TEST_ADDRESS_BYTES,
} from "./validation-fixtures.js";

export const phaseAConfig = {
  expectedNetworkId: 0n,
  minFeeA: 0n,
  minFeeB: 0n,
  concurrency: 1,
  strictnessProfile: "phase-a-unit",
};

export const addressAtRawNetworkNibble = (networkNibble: number): Buffer => {
  const address = Buffer.from(TEST_ADDRESS_BYTES);
  address[0] = (address[0] & 0xf0) | networkNibble;
  return address;
};

export const runPhaseA = (
  queued: Parameters<typeof runPhaseAValidation>[0],
  config = phaseAConfig,
) => Effect.runPromise(runPhaseAValidation(queued, config));

export const queuedNativeTx = (
  fixture: Pick<ReturnType<typeof makeNativeTx>, "txId" | "txCbor">,
) => makeQueued(fixture.txId, fixture.txCbor);

export const expectSinglePhaseAAcceptance = async (
  fixture: Pick<ReturnType<typeof makeNativeTx>, "txId" | "txCbor">,
): Promise<PhaseAValidatedTx> => {
  const result = await runPhaseA([queuedNativeTx(fixture)]);
  expect(result.rejected).toHaveLength(0);
  expect(result.accepted).toHaveLength(1);
  return result.accepted[0];
};

export const expectSinglePhaseARejection = async (
  fixture: Pick<ReturnType<typeof makeNativeTx>, "txId" | "txCbor">,
  expectedCode: RejectCode,
  config = phaseAConfig,
): Promise<RejectedTx> => {
  const result = await runPhaseA([queuedNativeTx(fixture)], config);
  expect(result.accepted).toHaveLength(0);
  expect(result.rejected).toHaveLength(1);
  expect(result.rejected[0].code).toBe(expectedCode);
  return result.rejected[0];
};
