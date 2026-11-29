import {
  applyRound,
  emptyActiveState,
  encodeWordsLe,
  finishBlock,
  initializeWorkingValue,
  IV,
} from "./blake2b-compression.js";
import { encodeCbor, encodeCborArrayRaw } from "./codec/cbor.js";
import { aikenSerialisedPlutusDataBytes } from "./plutus-data-cbor.js";

export const MIDGARD_BLAKE2B_256_TRACE_VERSION = 1 as const;
export const MIDGARD_BLAKE2B_256_BLOCK_BYTES = 128;
export const MIDGARD_BLAKE2B_256_ROUNDS = 12;
export const MIDGARD_BLAKE2B_256_DIGEST_BYTES = 32;

export const MidgardBlake2b256TraceStages = Object.freeze({
  Ready: 0,
  Round: 1,
  Finish: 2,
  Terminal: 3,
} as const);

export type MidgardBlake2b256TraceStage =
  (typeof MidgardBlake2b256TraceStages)[keyof typeof MidgardBlake2b256TraceStages];

const PARAMETER_BLOCK = 0x0101_0020n;

export type MidgardBlake2b256TraceControl = {
  readonly version: typeof MIDGARD_BLAKE2B_256_TRACE_VERSION;
  readonly stage: MidgardBlake2b256TraceStage;
  readonly cursor: number;
  readonly totalLength: number;
  readonly chainingValue: Buffer;
  readonly activeBlock: Buffer;
  readonly activeBlockLength: number;
  readonly workingValue: Buffer;
  readonly round: number;
};

export type MidgardBlake2b256TraceStep = {
  readonly control: MidgardBlake2b256TraceControl;
  readonly block: Buffer | null;
  readonly next: MidgardBlake2b256TraceControl;
};

// Callers bind a non-empty domain/framing prefix before any streamed content.
// The parameter-mixed IV is fixed, so it is encoded once. Well-formedness
// checks compare against it on every cursor-0 step; fresh controls get a copy.
const INITIAL_CHAINING_VALUE: Buffer = (() => {
  const words = [...IV];
  words[0] = words[0]! ^ PARAMETER_BLOCK;
  return encodeWordsLe(words);
})();

const initialChainingValue = (): Buffer => Buffer.from(INITIAL_CHAINING_VALUE);

const isZeroFrom = (bytes: Uint8Array, start: number): boolean => {
  for (let index = start; index < bytes.length; index += 1) {
    if (bytes[index] !== 0) return false;
  }
  return true;
};

export const isWellFormedMidgardBlake2b256TraceControl = (
  control: MidgardBlake2b256TraceControl,
): boolean => {
  if (
    control.version !== MIDGARD_BLAKE2B_256_TRACE_VERSION ||
    !Number.isSafeInteger(control.stage) ||
    control.stage < MidgardBlake2b256TraceStages.Ready ||
    control.stage > MidgardBlake2b256TraceStages.Terminal ||
    !Number.isSafeInteger(control.cursor) ||
    control.cursor < 0 ||
    !Number.isSafeInteger(control.totalLength) ||
    control.totalLength <= 0 ||
    control.cursor > control.totalLength ||
    control.chainingValue.length !== 64 ||
    !Number.isSafeInteger(control.activeBlockLength) ||
    !Number.isSafeInteger(control.round)
  ) {
    return false;
  }
  if (
    control.cursor === 0 &&
    !control.chainingValue.equals(INITIAL_CHAINING_VALUE)
  ) {
    return false;
  }
  if (
    control.stage === MidgardBlake2b256TraceStages.Ready ||
    control.stage === MidgardBlake2b256TraceStages.Terminal
  ) {
    return (
      control.activeBlock.length === 0 &&
      control.activeBlockLength === 0 &&
      control.workingValue.length === 0 &&
      control.round === 0 &&
      (control.stage === MidgardBlake2b256TraceStages.Ready
        ? control.cursor < control.totalLength &&
          control.cursor % MIDGARD_BLAKE2B_256_BLOCK_BYTES === 0
        : control.cursor === control.totalLength)
    );
  }
  const expectedLength = Math.min(
    MIDGARD_BLAKE2B_256_BLOCK_BYTES,
    control.totalLength - control.cursor,
  );
  return (
    control.cursor < control.totalLength &&
    control.cursor % MIDGARD_BLAKE2B_256_BLOCK_BYTES === 0 &&
    control.activeBlock.length === MIDGARD_BLAKE2B_256_BLOCK_BYTES &&
    control.activeBlockLength === expectedLength &&
    (control.activeBlockLength === MIDGARD_BLAKE2B_256_BLOCK_BYTES ||
      isZeroFrom(control.activeBlock, control.activeBlockLength)) &&
    control.workingValue.length === 128 &&
    (control.stage === MidgardBlake2b256TraceStages.Round
      ? control.round >= 0 && control.round < MIDGARD_BLAKE2B_256_ROUNDS
      : control.round === MIDGARD_BLAKE2B_256_ROUNDS)
  );
};

export const initialMidgardBlake2b256TraceControl = (
  totalLength: number,
): MidgardBlake2b256TraceControl => {
  const control = {
    version: MIDGARD_BLAKE2B_256_TRACE_VERSION,
    stage: MidgardBlake2b256TraceStages.Ready,
    cursor: 0,
    totalLength,
    chainingValue: initialChainingValue(),
    ...emptyActiveState,
  } satisfies MidgardBlake2b256TraceControl;
  if (!isWellFormedMidgardBlake2b256TraceControl(control)) {
    throw new Error("Invalid V1 BLAKE2b-256 trace total length");
  }
  return control;
};

export const encodeMidgardBlake2b256TraceControl = (
  control: MidgardBlake2b256TraceControl,
): Buffer => {
  if (!isWellFormedMidgardBlake2b256TraceControl(control)) {
    throw new Error("Invalid V1 BLAKE2b-256 trace control");
  }
  return encodeCborArrayRaw([
    encodeCbor(1n),
    encodeCbor(BigInt(control.stage)),
    encodeCbor(BigInt(control.cursor)),
    encodeCbor(BigInt(control.totalLength)),
    aikenSerialisedPlutusDataBytes(control.chainingValue),
    aikenSerialisedPlutusDataBytes(control.activeBlock),
    encodeCbor(BigInt(control.activeBlockLength)),
    aikenSerialisedPlutusDataBytes(control.workingValue),
    encodeCbor(BigInt(control.round)),
  ]);
};

export const advanceMidgardBlake2b256Trace = ({
  control,
  block,
}: {
  readonly control: MidgardBlake2b256TraceControl;
  readonly block?: Uint8Array | null;
}): MidgardBlake2b256TraceControl | null => {
  try {
    if (!isWellFormedMidgardBlake2b256TraceControl(control)) return null;
    if (control.stage === MidgardBlake2b256TraceStages.Ready) {
      const expectedLength = Math.min(
        MIDGARD_BLAKE2B_256_BLOCK_BYTES,
        control.totalLength - control.cursor,
      );
      if (
        block === null ||
        block === undefined ||
        block.length !== expectedLength
      ) {
        return null;
      }
      const activeBlock = Buffer.alloc(MIDGARD_BLAKE2B_256_BLOCK_BYTES);
      activeBlock.set(block);
      const bytesCompressed = control.cursor + expectedLength;
      const next = {
        ...control,
        stage: MidgardBlake2b256TraceStages.Round,
        activeBlock,
        activeBlockLength: expectedLength,
        workingValue: initializeWorkingValue({
          chainingValue: control.chainingValue,
          bytesCompressed,
          final: bytesCompressed === control.totalLength,
        }),
        round: 0,
      };
      return isWellFormedMidgardBlake2b256TraceControl(next) ? next : null;
    }
    if (block !== null && block !== undefined) return null;
    if (control.stage === MidgardBlake2b256TraceStages.Round) {
      const round = control.round + 1;
      const next = {
        ...control,
        stage:
          round === MIDGARD_BLAKE2B_256_ROUNDS
            ? MidgardBlake2b256TraceStages.Finish
            : MidgardBlake2b256TraceStages.Round,
        workingValue: applyRound({
          workingValue: control.workingValue,
          activeBlock: control.activeBlock,
          round: control.round,
        }),
        round,
      };
      return isWellFormedMidgardBlake2b256TraceControl(next) ? next : null;
    }
    if (control.stage === MidgardBlake2b256TraceStages.Finish) {
      const cursor = control.cursor + control.activeBlockLength;
      const next = {
        ...control,
        stage:
          cursor === control.totalLength
            ? MidgardBlake2b256TraceStages.Terminal
            : MidgardBlake2b256TraceStages.Ready,
        cursor,
        chainingValue: finishBlock({
          chainingValue: control.chainingValue,
          workingValue: control.workingValue,
        }),
        ...emptyActiveState,
      };
      return isWellFormedMidgardBlake2b256TraceControl(next) ? next : null;
    }
    return null;
  } catch {
    return null;
  }
};

export const digestMidgardBlake2b256Trace = (
  control: MidgardBlake2b256TraceControl,
): Buffer | null =>
  isWellFormedMidgardBlake2b256TraceControl(control) &&
  control.stage === MidgardBlake2b256TraceStages.Terminal
    ? control.chainingValue.subarray(0, MIDGARD_BLAKE2B_256_DIGEST_BYTES)
    : null;

export const buildMidgardBlake2b256Trace = (
  message: Uint8Array,
): readonly MidgardBlake2b256TraceStep[] => {
  const bytes = Buffer.from(message);
  let control = initialMidgardBlake2b256TraceControl(bytes.length);
  const steps: MidgardBlake2b256TraceStep[] = [];
  while (control.stage !== MidgardBlake2b256TraceStages.Terminal) {
    const block =
      control.stage === MidgardBlake2b256TraceStages.Ready
        ? bytes.subarray(
            control.cursor,
            control.cursor + MIDGARD_BLAKE2B_256_BLOCK_BYTES,
          )
        : null;
    const next = advanceMidgardBlake2b256Trace({ control, block });
    if (next === null || !isWellFormedMidgardBlake2b256TraceControl(next)) {
      throw new Error("V1 BLAKE2b-256 trace failed closed");
    }
    steps.push({ control, block, next });
    control = next;
  }
  return steps;
};
