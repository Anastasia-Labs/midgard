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

export const MIDGARD_BLAKE2B_224_TRACE_VERSION = 1 as const;
export const MIDGARD_BLAKE2B_BLOCK_BYTES = 128;
export const MIDGARD_BLAKE2B_ROUNDS = 12;
export const MIDGARD_BLAKE2B_224_DIGEST_BYTES = 28;

export const MidgardBlake2b224TraceStages = Object.freeze({
  Ready: 0,
  Round: 1,
  Finish: 2,
  Terminal: 3,
} as const);

export type MidgardBlake2b224TraceStage =
  (typeof MidgardBlake2b224TraceStages)[keyof typeof MidgardBlake2b224TraceStages];

const PARAMETER_BLOCK = 0x0101_001cn;

export type MidgardBlake2b224TraceControl = {
  readonly version: typeof MIDGARD_BLAKE2B_224_TRACE_VERSION;
  readonly stage: MidgardBlake2b224TraceStage;
  readonly cursor: number;
  readonly totalLength: number;
  readonly chainingValue: Buffer;
  readonly activeBlock: Buffer;
  readonly activeBlockLength: number;
  readonly workingValue: Buffer;
  readonly round: number;
};

export type MidgardBlake2b224TraceStep = {
  readonly control: MidgardBlake2b224TraceControl;
  readonly block: Buffer | null;
  readonly next: MidgardBlake2b224TraceControl;
};

// This trace hashes a Cardano/Midgard script identity message, which always
// contains at least the one-byte language discriminator before script bytes.
const initialChainingValue = (): Buffer => {
  const words = [...IV];
  words[0] = words[0]! ^ PARAMETER_BLOCK;
  return encodeWordsLe(words);
};

export const isWellFormedMidgardBlake2b224TraceControl = (
  control: MidgardBlake2b224TraceControl,
): boolean => {
  if (
    control.version !== MIDGARD_BLAKE2B_224_TRACE_VERSION ||
    !Number.isSafeInteger(control.stage) ||
    control.stage < MidgardBlake2b224TraceStages.Ready ||
    control.stage > MidgardBlake2b224TraceStages.Terminal ||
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
    !control.chainingValue.equals(initialChainingValue())
  ) {
    return false;
  }
  if (
    control.stage === MidgardBlake2b224TraceStages.Ready ||
    control.stage === MidgardBlake2b224TraceStages.Terminal
  ) {
    return (
      control.activeBlock.length === 0 &&
      control.activeBlockLength === 0 &&
      control.workingValue.length === 0 &&
      control.round === 0 &&
      (control.stage === MidgardBlake2b224TraceStages.Ready
        ? control.cursor < control.totalLength &&
          control.cursor % MIDGARD_BLAKE2B_BLOCK_BYTES === 0
        : control.cursor === control.totalLength)
    );
  }
  const expectedLength = Math.min(
    MIDGARD_BLAKE2B_BLOCK_BYTES,
    control.totalLength - control.cursor,
  );
  return (
    control.cursor < control.totalLength &&
    control.cursor % MIDGARD_BLAKE2B_BLOCK_BYTES === 0 &&
    control.activeBlock.length === MIDGARD_BLAKE2B_BLOCK_BYTES &&
    control.activeBlockLength === expectedLength &&
    (control.activeBlockLength === MIDGARD_BLAKE2B_BLOCK_BYTES ||
      control.activeBlock
        .subarray(control.activeBlockLength)
        .every((byte) => byte === 0)) &&
    control.workingValue.length === 128 &&
    (control.stage === MidgardBlake2b224TraceStages.Round
      ? control.round >= 0 && control.round < MIDGARD_BLAKE2B_ROUNDS
      : control.round === MIDGARD_BLAKE2B_ROUNDS)
  );
};

export const initialMidgardBlake2b224TraceControl = (
  totalLength: number,
): MidgardBlake2b224TraceControl => {
  const control = {
    version: MIDGARD_BLAKE2B_224_TRACE_VERSION,
    stage: MidgardBlake2b224TraceStages.Ready,
    cursor: 0,
    totalLength,
    chainingValue: initialChainingValue(),
    ...emptyActiveState,
  } satisfies MidgardBlake2b224TraceControl;
  if (!isWellFormedMidgardBlake2b224TraceControl(control)) {
    throw new Error("Invalid V1 BLAKE2b-224 trace total length");
  }
  return control;
};

export const encodeMidgardBlake2b224TraceControl = (
  control: MidgardBlake2b224TraceControl,
): Buffer => {
  if (!isWellFormedMidgardBlake2b224TraceControl(control)) {
    throw new Error("Invalid V1 BLAKE2b-224 trace control");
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

export const advanceMidgardBlake2b224Trace = ({
  control,
  block,
}: {
  readonly control: MidgardBlake2b224TraceControl;
  readonly block?: Uint8Array | null;
}): MidgardBlake2b224TraceControl | null => {
  try {
    if (!isWellFormedMidgardBlake2b224TraceControl(control)) return null;
    if (control.stage === MidgardBlake2b224TraceStages.Ready) {
      const expectedLength = Math.min(
        MIDGARD_BLAKE2B_BLOCK_BYTES,
        control.totalLength - control.cursor,
      );
      if (
        block === null ||
        block === undefined ||
        block.length !== expectedLength
      ) {
        return null;
      }
      const activeBlock = Buffer.alloc(MIDGARD_BLAKE2B_BLOCK_BYTES);
      activeBlock.set(block);
      const bytesCompressed = control.cursor + expectedLength;
      const next = {
        ...control,
        stage: MidgardBlake2b224TraceStages.Round,
        activeBlock,
        activeBlockLength: expectedLength,
        workingValue: initializeWorkingValue({
          chainingValue: control.chainingValue,
          bytesCompressed,
          final: bytesCompressed === control.totalLength,
        }),
        round: 0,
      };
      return isWellFormedMidgardBlake2b224TraceControl(next) ? next : null;
    }
    if (block !== null && block !== undefined) return null;
    if (control.stage === MidgardBlake2b224TraceStages.Round) {
      const round = control.round + 1;
      const next = {
        ...control,
        stage:
          round === MIDGARD_BLAKE2B_ROUNDS
            ? MidgardBlake2b224TraceStages.Finish
            : MidgardBlake2b224TraceStages.Round,
        workingValue: applyRound({
          workingValue: control.workingValue,
          activeBlock: control.activeBlock,
          round: control.round,
        }),
        round,
      };
      return isWellFormedMidgardBlake2b224TraceControl(next) ? next : null;
    }
    if (control.stage === MidgardBlake2b224TraceStages.Finish) {
      const cursor = control.cursor + control.activeBlockLength;
      const next = {
        ...control,
        stage:
          cursor === control.totalLength
            ? MidgardBlake2b224TraceStages.Terminal
            : MidgardBlake2b224TraceStages.Ready,
        cursor,
        chainingValue: finishBlock({
          chainingValue: control.chainingValue,
          workingValue: control.workingValue,
        }),
        ...emptyActiveState,
      };
      return isWellFormedMidgardBlake2b224TraceControl(next) ? next : null;
    }
    return null;
  } catch {
    return null;
  }
};

export const digestMidgardBlake2b224Trace = (
  control: MidgardBlake2b224TraceControl,
): Buffer | null =>
  isWellFormedMidgardBlake2b224TraceControl(control) &&
  control.stage === MidgardBlake2b224TraceStages.Terminal
    ? control.chainingValue.subarray(0, MIDGARD_BLAKE2B_224_DIGEST_BYTES)
    : null;

export const buildMidgardBlake2b224Trace = (
  message: Uint8Array,
): readonly MidgardBlake2b224TraceStep[] => {
  const bytes = Buffer.from(message);
  let control = initialMidgardBlake2b224TraceControl(bytes.length);
  const steps: MidgardBlake2b224TraceStep[] = [];
  while (control.stage !== MidgardBlake2b224TraceStages.Terminal) {
    const block =
      control.stage === MidgardBlake2b224TraceStages.Ready
        ? bytes.subarray(
            control.cursor,
            control.cursor + MIDGARD_BLAKE2B_BLOCK_BYTES,
          )
        : null;
    const next = advanceMidgardBlake2b224Trace({ control, block });
    if (next === null || !isWellFormedMidgardBlake2b224TraceControl(next)) {
      throw new Error("V1 BLAKE2b-224 trace failed closed");
    }
    steps.push({ control, block, next });
    control = next;
  }
  return steps;
};
