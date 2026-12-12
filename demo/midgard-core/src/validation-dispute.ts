import {
  MIDGARD_CONSENSUS_LIMITS,
  MIDGARD_VALIDATION_DISPUTE_VERSION,
} from "./consensus-profile.js";
import { SELECTED_DEPLOYMENT_PROFILE } from "./deployment-profile.js";
import {
  encodeMidgardValidationTraceDescriptor,
  type MidgardValidationTraceDescriptor,
  type MidgardValidationTraceProof,
  verifyMidgardValidationTraceProof,
} from "./validation-trace.js";

/** C: each side's cumulative move budget (the chess clock). */
export const MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS =
  SELECTED_DEPLOYMENT_PROFILE.timing.dispute_side_clock_ms;
/** L_d: the longest validity range any dispute move may carry. */
export const MIDGARD_VALIDATION_DISPUTE_MAX_VALIDITY_RANGE_MS =
  SELECTED_DEPLOYMENT_PROFILE.timing.dispute_max_validity_range_ms;
/** R: the allowance for everything after the game leaves ReadyForOneStep. */
export const MIDGARD_VALIDATION_DISPUTE_RESOLUTION_ALLOWANCE_MS =
  SELECTED_DEPLOYMENT_PROFILE.timing.dispute_resolution_allowance_ms;
const MIDGARD_VALIDATION_DISPUTE_MAX_BISECTION_ROUNDS =
  MIDGARD_CONSENSUS_LIMITS.maxValidationBisectionRounds;
/**
 * The most clock-charged moves a thread can make: the defense post, every
 * reveal on both sides, the ReadyForOneStep exit and the late landing of the
 * last timeout or exit (`2·rounds + 3`).
 */
export const MIDGARD_VALIDATION_DISPUTE_MAX_THREAD_CHARGED_MOVES =
  2 * MIDGARD_VALIDATION_DISPUTE_MAX_BISECTION_ROUNDS + 3;
/** D_case = `2C + 2(2·rounds + 3)·L_d + R`, mirroring the validator's bound. */
export const MIDGARD_VALIDATION_DISPUTE_MAX_DURATION_MS =
  2 * MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS +
  2 *
    MIDGARD_VALIDATION_DISPUTE_MAX_THREAD_CHARGED_MOVES *
    MIDGARD_VALIDATION_DISPUTE_MAX_VALIDITY_RANGE_MS +
  MIDGARD_VALIDATION_DISPUTE_RESOLUTION_ALLOWANCE_MS;
/**
 * The fee reserve the defender posts with each thread: every charged move at
 * the per-move cap, mirroring the validator's `thread_fee_reserve_lovelace`.
 */
export const MIDGARD_VALIDATION_DISPUTE_THREAD_FEE_RESERVE_LOVELACE =
  BigInt(MIDGARD_VALIDATION_DISPUTE_MAX_THREAD_CHARGED_MOVES) *
  BigInt(SELECTED_DEPLOYMENT_PROFILE.limits.max_dispute_move_fee_lovelace);

type MidgardValidationDisputeTurn =
  | {
      readonly type: "awaitingOperator";
      readonly midpoint: number;
    }
  | {
      readonly type: "awaitingChallenger";
      readonly midpoint: number;
      readonly operatorMidpointHash: Buffer;
    }
  | {
      readonly type: "readyForOneStep";
    };

export type MidgardValidationDispute = {
  readonly version: typeof MIDGARD_VALIDATION_DISPUTE_VERSION;
  readonly operatorDescriptor: MidgardValidationTraceDescriptor;
  readonly challengerDescriptor: MidgardValidationTraceDescriptor;
  readonly lowIndex: number;
  readonly highIndex: number;
  readonly agreedLowHash: Buffer;
  readonly operatorHighHash: Buffer;
  readonly challengerHighHash: Buffer;
  readonly round: number;
  readonly turnStartedAt: number;
  readonly operatorClockMs: number;
  readonly challengerClockMs: number;
  readonly turn: MidgardValidationDisputeTurn;
};

const requireSafeUnsigned = (value: number, field: string): number => {
  if (!Number.isSafeInteger(value) || value < 0) {
    throw new Error(`${field} must be a non-negative safe integer`);
  }
  return value;
};

const requireDescriptor = (
  descriptor: MidgardValidationTraceDescriptor,
  field: string,
): void => {
  try {
    encodeMidgardValidationTraceDescriptor(descriptor);
  } catch (cause) {
    throw new Error(
      `${field} is not a valid V1 descriptor: ${
        cause instanceof Error ? cause.message : String(cause)
      }`,
    );
  }
};

const hashesEqual = (left: Uint8Array, right: Uint8Array): boolean =>
  Buffer.from(left).equals(Buffer.from(right));

const midpoint = (low: number, high: number): number =>
  low + Math.floor((high - low) / 2);

const nextTurn = (low: number, high: number): MidgardValidationDisputeTurn =>
  high === low + 1
    ? { type: "readyForOneStep" }
    : { type: "awaitingOperator", midpoint: midpoint(low, high) };

/** A move's validity range: lower and upper bounds, at most L_d apart. */
type MidgardValidationDisputeMoveTime = {
  readonly currentTimeLower: number;
  readonly currentTimeUpper: number;
};

const requireVersion = (dispute: MidgardValidationDispute): void => {
  if (dispute.version !== MIDGARD_VALIDATION_DISPUTE_VERSION) {
    throw new Error("Unsupported validation dispute version");
  }
};

const requireMoveTime = ({
  currentTimeLower,
  currentTimeUpper,
}: MidgardValidationDisputeMoveTime): void => {
  requireSafeUnsigned(currentTimeLower, "currentTimeLower");
  requireSafeUnsigned(currentTimeUpper, "currentTimeUpper");
  if (currentTimeUpper < currentTimeLower) {
    throw new Error("Validation dispute move range is inverted");
  }
  if (
    currentTimeUpper - currentTimeLower >
    MIDGARD_VALIDATION_DISPUTE_MAX_VALIDITY_RANGE_MS
  ) {
    throw new Error("Validation dispute move range exceeds L_d");
  }
};

/**
 * The mover's clock after a move: the move is charged the time since the turn
 * started, read from its lower bound, and never credited.
 */
const charge = (
  clock: number,
  turnStartedAt: number,
  currentTimeLower: number,
): number => {
  const elapsed = Math.max(0, currentTimeLower - turnStartedAt);
  if (elapsed > clock) {
    throw new Error("Validation dispute mover's clock has run out");
  }
  return clock - elapsed;
};

const midgardValidationDescriptorsCanDispute = (
  operator: MidgardValidationTraceDescriptor,
  challenger: MidgardValidationTraceDescriptor,
): boolean => {
  try {
    requireDescriptor(operator, "operatorDescriptor");
    requireDescriptor(challenger, "challengerDescriptor");
    return (
      operator.machineVersion === challenger.machineVersion &&
      operator.stepCount === challenger.stepCount &&
      hashesEqual(operator.initialStateHash, challenger.initialStateHash) &&
      (!hashesEqual(operator.terminalStateHash, challenger.terminalStateHash) ||
        operator.verdict !== challenger.verdict ||
        !hashesEqual(operator.rejectionCodeHash, challenger.rejectionCodeHash))
    );
  } catch {
    return false;
  }
};

/** M/2: how long after the challenged block's commit time a case may open. */
export const MIDGARD_VALIDATION_CASE_OPEN_WINDOW_MS = Math.floor(
  MIDGARD_CONSENSUS_LIMITS.blockMaturityMs / 2,
);

export const openMidgardValidationDispute = ({
  operatorDescriptor,
  challengerDescriptor,
  agreedLowHash = operatorDescriptor.initialStateHash,
  sourceTimeUpper,
}: {
  readonly operatorDescriptor: MidgardValidationTraceDescriptor;
  readonly challengerDescriptor: MidgardValidationTraceDescriptor;
  /** Defaults to the operator descriptor's initial state hash. */
  readonly agreedLowHash?: Buffer;
  /** The upper bound of the VerifySource transaction that starts the game. */
  readonly sourceTimeUpper: number;
}): MidgardValidationDispute => {
  requireSafeUnsigned(sourceTimeUpper, "sourceTimeUpper");
  if (
    !midgardValidationDescriptorsCanDispute(
      operatorDescriptor,
      challengerDescriptor,
    )
  ) {
    throw new Error("Validation trace descriptors cannot be disputed");
  }
  if (operatorDescriptor.stepCount <= 0) {
    throw new Error("Validation dispute requires at least one transition");
  }
  return {
    version: MIDGARD_VALIDATION_DISPUTE_VERSION,
    operatorDescriptor,
    challengerDescriptor,
    lowIndex: 0,
    highIndex: operatorDescriptor.stepCount,
    agreedLowHash,
    operatorHighHash: operatorDescriptor.terminalStateHash,
    challengerHighHash: challengerDescriptor.terminalStateHash,
    round: 0,
    turnStartedAt: sourceTimeUpper,
    operatorClockMs: MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS,
    challengerClockMs: MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS,
    turn: nextTurn(0, operatorDescriptor.stepCount),
  };
};

export const revealMidgardValidationOperatorMidpoint = ({
  dispute,
  proof,
  ...time
}: {
  readonly dispute: MidgardValidationDispute;
  readonly proof: MidgardValidationTraceProof;
} & MidgardValidationDisputeMoveTime): MidgardValidationDispute => {
  requireVersion(dispute);
  requireMoveTime(time);
  if (dispute.turn.type !== "awaitingOperator") {
    throw new Error("Validation dispute is not awaiting the operator");
  }
  if (
    proof.stateIndex !== dispute.turn.midpoint ||
    !verifyMidgardValidationTraceProof({
      descriptor: dispute.operatorDescriptor,
      proof,
    })
  ) {
    throw new Error("Invalid operator midpoint proof");
  }
  return {
    ...dispute,
    turnStartedAt: time.currentTimeUpper,
    operatorClockMs: charge(
      dispute.operatorClockMs,
      dispute.turnStartedAt,
      time.currentTimeLower,
    ),
    turn: {
      type: "awaitingChallenger",
      midpoint: dispute.turn.midpoint,
      operatorMidpointHash: proof.stateHash,
    },
  };
};

export const revealMidgardValidationChallengerMidpoint = ({
  dispute,
  proof,
  ...time
}: {
  readonly dispute: MidgardValidationDispute;
  readonly proof: MidgardValidationTraceProof;
} & MidgardValidationDisputeMoveTime): MidgardValidationDispute => {
  requireVersion(dispute);
  requireMoveTime(time);
  if (dispute.turn.type !== "awaitingChallenger") {
    throw new Error("Validation dispute is not awaiting the challenger");
  }
  if (
    proof.stateIndex !== dispute.turn.midpoint ||
    !verifyMidgardValidationTraceProof({
      descriptor: dispute.challengerDescriptor,
      proof,
    })
  ) {
    throw new Error("Invalid challenger midpoint proof");
  }
  const midpointAgrees = hashesEqual(
    dispute.turn.operatorMidpointHash,
    proof.stateHash,
  );
  const nextLow = midpointAgrees ? dispute.turn.midpoint : dispute.lowIndex;
  const nextHigh = midpointAgrees ? dispute.highIndex : dispute.turn.midpoint;
  if (nextHigh <= nextLow) {
    throw new Error("Validation dispute bisection did not make progress");
  }
  const round = dispute.round + 1;
  if (round > MIDGARD_VALIDATION_DISPUTE_MAX_BISECTION_ROUNDS) {
    throw new Error("Validation dispute exceeded the bisection-round bound");
  }
  return {
    ...dispute,
    lowIndex: nextLow,
    highIndex: nextHigh,
    agreedLowHash: midpointAgrees ? proof.stateHash : dispute.agreedLowHash,
    operatorHighHash: midpointAgrees
      ? dispute.operatorHighHash
      : dispute.turn.operatorMidpointHash,
    challengerHighHash: midpointAgrees
      ? dispute.challengerHighHash
      : proof.stateHash,
    round,
    turnStartedAt: time.currentTimeUpper,
    challengerClockMs: charge(
      dispute.challengerClockMs,
      dispute.turnStartedAt,
      time.currentTimeLower,
    ),
    turn: nextTurn(nextLow, nextHigh),
  };
};

/**
 * The only exit from ReadyForOneStep: the challenger's move, charged to the
 * challenger's clock. The game state is otherwise unchanged.
 */
export const enterMidgardValidationDisputeResolution = ({
  dispute,
  ...time
}: {
  readonly dispute: MidgardValidationDispute;
} & MidgardValidationDisputeMoveTime): MidgardValidationDispute => {
  requireVersion(dispute);
  requireMoveTime(time);
  if (dispute.turn.type !== "readyForOneStep") {
    throw new Error("Validation dispute is not ready for one-step resolution");
  }
  return {
    ...dispute,
    turnStartedAt: time.currentTimeUpper,
    challengerClockMs: charge(
      dispute.challengerClockMs,
      dispute.turnStartedAt,
      time.currentTimeLower,
    ),
  };
};
