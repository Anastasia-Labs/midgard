/**
 * Test oracles: drive a CEK hash/blob/integer machine over a whole message and
 * record every step, through the machines' exported entry points.
 */
import {
  advanceMidgardBlake2b256Trace,
  advanceMidgardCekDataInteger,
  advanceMidgardCekSourceBlob,
  initialMidgardBlake2b256TraceControl,
  initialMidgardCekDataIntegerControl,
  initialMidgardCekSourceBlobControl,
  isWellFormedMidgardBlake2b256TraceControl,
  isWellFormedMidgardCekDataIntegerControl,
  MIDGARD_BLAKE2B_256_BLOCK_BYTES,
  type MidgardBlake2b256TraceControl,
  MidgardBlake2b256TraceStages,
  type MidgardCekDataIntegerControl,
  MidgardCekDataIntegerStages,
  type MidgardCekSourceBlobControl,
  MidgardCekSourceBlobStages,
  nextMidgardCekDataIntegerSpan,
  nextMidgardCekSourceBlobSpan,
} from "../src/index.js";

export const buildMidgardBlake2b256Trace = (message: Uint8Array) => {
  const bytes = Buffer.from(message);
  let control = initialMidgardBlake2b256TraceControl(bytes.length);
  const steps: {
    readonly control: MidgardBlake2b256TraceControl;
    readonly block: Buffer | null;
    readonly next: MidgardBlake2b256TraceControl;
  }[] = [];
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

type Step<Control> = {
  readonly control: Control;
  readonly sourceBytes: Buffer | null;
  readonly next: Control;
};

const sourceSlice = (
  bytes: Buffer,
  sourceStart: number,
  span: { readonly absoluteStart: number; readonly length: number } | null,
) =>
  span === null
    ? null
    : bytes.subarray(
        span.absoluteStart - sourceStart,
        span.absoluteStart - sourceStart + span.length,
      );

export const buildMidgardCekSourceBlobTrace = ({
  sourceStart,
  source,
}: {
  readonly sourceStart: number;
  readonly source: Uint8Array;
}) => {
  const bytes = Buffer.from(source);
  const initial = initialMidgardCekSourceBlobControl({
    sourceStart,
    sourceLength: bytes.length,
  });
  const steps: Step<MidgardCekSourceBlobControl>[] = [];
  let control = initial;
  while (control.stage !== MidgardCekSourceBlobStages.Terminal) {
    const sourceBytes = sourceSlice(
      bytes,
      sourceStart,
      nextMidgardCekSourceBlobSpan(control),
    );
    const next = advanceMidgardCekSourceBlob({ control, sourceBytes });
    if (next === null) {
      throw new Error("V1 CEK source blob trace failed closed");
    }
    steps.push({ control, sourceBytes, next });
    control = next;
  }
  return { initial, steps, terminal: control };
};

export const buildMidgardCekDataIntegerTrace = ({
  sourceStart,
  source,
}: {
  readonly sourceStart: number;
  readonly source: Uint8Array;
}) => {
  const bytes = Buffer.from(source);
  const sourceEnd = sourceStart + bytes.length;
  const initial = initialMidgardCekDataIntegerControl({
    sourceStart,
    sourceLength: bytes.length,
  });
  const steps: Step<MidgardCekDataIntegerControl>[] = [];
  let control = initial;
  while (control.stage !== MidgardCekDataIntegerStages.Terminal) {
    const sourceBytes = sourceSlice(
      bytes,
      sourceStart,
      nextMidgardCekDataIntegerSpan(control, sourceEnd),
    );
    const next = advanceMidgardCekDataInteger({
      control,
      sourceBytes,
      sourceEnd,
    });
    if (next === null || !isWellFormedMidgardCekDataIntegerControl(next)) {
      throw new Error("V1 CEK Data integer trace failed closed");
    }
    steps.push({ control, sourceBytes, next });
    control = next;
  }
  if (control.sourceLength !== bytes.length)
    throw new Error("V1 CEK Data integer trace failed closed: trailing bytes");
  return { initial, steps, terminal: control };
};
