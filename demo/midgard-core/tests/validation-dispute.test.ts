import { describe, expect, it } from "vitest";

import {
  buildMidgardValidationTraceTree,
  enterMidgardValidationDisputeResolution,
  MIDGARD_VALIDATION_DISPUTE_MAX_VALIDITY_RANGE_MS,
  MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS,
  MIDGARD_VALIDATION_NO_REJECTION_CODE_HASH,
  openMidgardValidationDispute,
  revealMidgardValidationChallengerMidpoint,
  revealMidgardValidationOperatorMidpoint,
} from "../src/index.js";

const hash = (byte: number): Buffer => Buffer.alloc(32, byte);

const trees = () => ({
  operator: buildMidgardValidationTraceTree(
    [hash(1), hash(2), hash(3), hash(4)],
    "accepted",
  ),
  challenger: buildMidgardValidationTraceTree(
    [hash(1), hash(2), hash(5), hash(6)],
    "accepted",
  ),
});

describe("validation dispute orchestration", () => {
  it("bisects to the first differing transition with exact turns", () => {
    const { operator, challenger } = trees();
    const opened = openMidgardValidationDispute({
      operatorDescriptor: operator.descriptor,
      challengerDescriptor: challenger.descriptor,
      sourceTimeUpper: 100,
    });
    expect(opened.turn).toEqual({ type: "awaitingOperator", midpoint: 1 });

    const awaitingChallenger = revealMidgardValidationOperatorMidpoint({
      dispute: opened,
      proof: operator.proofs[1]!,
      currentTimeLower: 101,
      currentTimeUpper: 101,
    });
    const secondRound = revealMidgardValidationChallengerMidpoint({
      dispute: awaitingChallenger,
      proof: challenger.proofs[1]!,
      currentTimeLower: 102,
      currentTimeUpper: 102,
    });
    expect(secondRound).toMatchObject({
      lowIndex: 1,
      highIndex: 3,
      round: 1,
      turn: { type: "awaitingOperator", midpoint: 2 },
    });

    const withOperatorDifference = revealMidgardValidationOperatorMidpoint({
      dispute: secondRound,
      proof: operator.proofs[2]!,
      currentTimeLower: 103,
      currentTimeUpper: 103,
    });
    const ready = revealMidgardValidationChallengerMidpoint({
      dispute: withOperatorDifference,
      proof: challenger.proofs[2]!,
      currentTimeLower: 104,
      currentTimeUpper: 104,
    });
    expect(ready).toMatchObject({
      lowIndex: 1,
      highIndex: 2,
      round: 2,
      turn: { type: "readyForOneStep" },
    });
    expect(ready.agreedLowHash).toEqual(hash(2));
    expect(ready.operatorHighHash).toEqual(hash(3));
    expect(ready.challengerHighHash).toEqual(hash(5));
  });

  it("fails closed for same claims, stale moves, and bad proofs", () => {
    const { operator, challenger } = trees();
    expect(() =>
      openMidgardValidationDispute({
        operatorDescriptor: operator.descriptor,
        challengerDescriptor: {
          ...operator.descriptor,
          rejectionCodeHash: MIDGARD_VALIDATION_NO_REJECTION_CODE_HASH,
        },
        sourceTimeUpper: 0,
      }),
    ).toThrow(/cannot be disputed/u);

    const opened = openMidgardValidationDispute({
      operatorDescriptor: operator.descriptor,
      challengerDescriptor: challenger.descriptor,
      sourceTimeUpper: 100,
    });
    expect(() =>
      revealMidgardValidationOperatorMidpoint({
        dispute: opened,
        proof: { ...operator.proofs[1]!, stateHash: hash(99) },
        currentTimeLower: 101,
        currentTimeUpper: 101,
      }),
    ).toThrow(/Invalid operator midpoint proof/u);
    expect(() =>
      revealMidgardValidationOperatorMidpoint({
        dispute: opened,
        proof: operator.proofs[1]!,
        currentTimeLower: opened.turnStartedAt + opened.operatorClockMs + 1,
        currentTimeUpper: opened.turnStartedAt + opened.operatorClockMs + 1,
      }),
    ).toThrow(/clock has run out/u);
  });

  it("charges each side the time from the turn start to its move's lower bound", () => {
    const { operator, challenger } = trees();
    const opened = openMidgardValidationDispute({
      operatorDescriptor: operator.descriptor,
      challengerDescriptor: challenger.descriptor,
      sourceTimeUpper: 1_000,
    });
    expect(opened).toMatchObject({
      turnStartedAt: 1_000,
      operatorClockMs: MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS,
      challengerClockMs: MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS,
    });
    const awaitingChallenger = revealMidgardValidationOperatorMidpoint({
      dispute: opened,
      proof: operator.proofs[1]!,
      currentTimeLower: 1_100,
      currentTimeUpper:
        1_100 + MIDGARD_VALIDATION_DISPUTE_MAX_VALIDITY_RANGE_MS,
    });
    expect(awaitingChallenger).toMatchObject({
      turnStartedAt: 1_100 + MIDGARD_VALIDATION_DISPUTE_MAX_VALIDITY_RANGE_MS,
      operatorClockMs: MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS - 100,
      challengerClockMs: MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS,
    });
    // A lower bound before the turn start is charged nothing.
    const secondRound = revealMidgardValidationChallengerMidpoint({
      dispute: awaitingChallenger,
      proof: challenger.proofs[1]!,
      currentTimeLower: 1_100,
      currentTimeUpper: 1_200,
    });
    expect(secondRound.challengerClockMs).toBe(
      MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS,
    );
    expect(() =>
      revealMidgardValidationOperatorMidpoint({
        dispute: secondRound,
        proof: operator.proofs[2]!,
        currentTimeLower: 1_300,
        currentTimeUpper:
          1_301 + MIDGARD_VALIDATION_DISPUTE_MAX_VALIDITY_RANGE_MS,
      }),
    ).toThrow(/exceeds L_d/u);
  });

  it("charges EnterResolution to the challenger and refuses it mid-bisection", () => {
    const { operator, challenger } = trees();
    const opened = openMidgardValidationDispute({
      operatorDescriptor: operator.descriptor,
      challengerDescriptor: {
        ...challenger.descriptor,
      },
      sourceTimeUpper: 0,
    });
    expect(() =>
      enterMidgardValidationDisputeResolution({
        dispute: opened,
        currentTimeLower: 0,
        currentTimeUpper: 0,
      }),
    ).toThrow(/not ready/u);
    const ready = revealMidgardValidationChallengerMidpoint({
      dispute: revealMidgardValidationOperatorMidpoint({
        dispute: revealMidgardValidationChallengerMidpoint({
          dispute: revealMidgardValidationOperatorMidpoint({
            dispute: opened,
            proof: operator.proofs[1]!,
            currentTimeLower: 0,
            currentTimeUpper: 0,
          }),
          proof: challenger.proofs[1]!,
          currentTimeLower: 0,
          currentTimeUpper: 0,
        }),
        proof: operator.proofs[2]!,
        currentTimeLower: 0,
        currentTimeUpper: 0,
      }),
      proof: challenger.proofs[2]!,
      currentTimeLower: 0,
      currentTimeUpper: 10,
    });
    const entered = enterMidgardValidationDisputeResolution({
      dispute: ready,
      currentTimeLower: 60,
      currentTimeUpper: 70,
    });
    expect(entered).toMatchObject({
      turnStartedAt: 70,
      operatorClockMs: MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS,
      challengerClockMs: MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS - 50,
      turn: { type: "readyForOneStep" },
    });
  });
});
