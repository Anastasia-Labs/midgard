import {
  advanceMidgardLedgerOutputScan,
  decodeMidgardFieldPreimage,
  finishMidgardLedgerOutputScan,
  initialMidgardLedgerOutputScanControl,
  midgardFieldCommitment,
  type MidgardLedgerOutputScanControl,
  MidgardLedgerOutputScanStages,
  selectMidgardFieldCarriageTier,
} from "@al-ft/midgard-core";
import { computeHash32 } from "@al-ft/midgard-core/codec/hash";
import { type RejectionReason } from "@al-ft/midgard-sdk/core";
import {
  PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE,
  PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION,
  terminalVerdictContradiction,
  type VerdictSubject,
  verdictSubjectIsCanonical,
  VerdictSubjectSchema,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

import {
  claimedItem,
  claimedReasonReachesPhase,
} from "../evidence/claimed-coordinate.js";
import {
  planTransactionOutputDatum,
  type TransactionOutputDatumPlan,
} from "./datum-plan.js";

export const TRANSACTION_OUTPUT_NON_CANONICAL_CATEGORY =
  "transactionOutputNonCanonical" as const;
export const TRANSACTION_OUTPUT_NON_CANONICAL_MAX_OUTPUT_BYTES = 16_384;
/** The terminal outcome of an output field 2 does not have (`rule.outcome_absent`). */
export const TRANSACTION_OUTPUT_OUTCOME_ABSENT = 3n;

const fail = (message: string): never => {
  throw new Error(`${TRANSACTION_OUTPUT_NON_CANONICAL_CATEGORY}: ${message}`);
};
export type TransactionOutputFinding = {
  readonly subject: VerdictSubject;
  readonly fieldIndex: 2;
  /**
   * Any integer the rejection codec admits; a rejection may name an output
   * field 2 lacks, a negative one included.
   */
  readonly itemIndex: bigint;
};

const AFTER_OUTPUT_NON_CANONICAL_PHASE8_ARMS = new Set([
  "MintDeclaredAssetLimit",
  "ScriptSourceMissing",
  "RedeemerMissing",
  "UnusedScriptWitness",
  "UnusedRedeemer",
  "MintItemMalformed",
]);

/**
 * Twin of Plutarch `TransactionOutputNonCanonical.pisAfterOutputNonCanonical`:
 * returns whether `reason` runs strictly after `OutputNonCanonical(outputIndex)`.
 */
export const isReasonAfterOutputNonCanonical = (
  reason: RejectionReason,
  outputIndex: bigint,
  bodyNetworkMismatch = false,
): boolean => {
  if (
    claimedReasonReachesPhase(
      reason,
      { body_network_mismatch: bodyNetworkMismatch },
      9,
    )
  ) {
    return true;
  }
  if (reason === "NetworkIdMismatch") {
    return !bodyNetworkMismatch && outputIndex === 0n;
  }
  if (typeof reason === "string") return false;
  if ("OutputNonCanonical" in reason) {
    return outputIndex < reason.OutputNonCanonical.output_index;
  }
  if ("OutputReferenceScriptMalformed" in reason) {
    return outputIndex <= reason.OutputReferenceScriptMalformed.output_index;
  }
  if ("OutputReferenceScriptNodeLimit" in reason) {
    return outputIndex <= reason.OutputReferenceScriptNodeLimit.output_index;
  }
  if ("OutputReferenceScriptDepthLimit" in reason) {
    return outputIndex <= reason.OutputReferenceScriptDepthLimit.output_index;
  }
  if ("ProtectedOutputSignerMissing" in reason) {
    return outputIndex <= reason.ProtectedOutputSignerMissing.output_index;
  }
  if ("PlutusScriptUndecodable" in reason) {
    return (
      reason.PlutusScriptUndecodable.item_kind === 1n &&
      outputIndex <= reason.PlutusScriptUndecodable.item_index
    );
  }
  const arm = Object.keys(reason)[0];
  return arm !== undefined && AFTER_OUTPUT_NON_CANONICAL_PHASE8_ARMS.has(arm);
};

export const classifyTransactionOutputFinding = ({
  subject,
  fieldIndex,
  itemIndex,
}: TransactionOutputFinding): TransactionOutputFinding => {
  if (!verdictSubjectIsCanonical(subject))
    fail("verdict subject is not canonical");
  if (fieldIndex !== 2) fail("only field 2 belongs to this family");
  if (typeof itemIndex !== "bigint") fail("output index is not an integer");
  if (subject.direction === PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION) {
    const reason = subject.rejection_reason;
    if (reason === null) return fail("forced subject omitted its reason");
    if (typeof reason !== "string" && "OutputNonCanonical" in reason) {
      if (reason.OutputNonCanonical.output_index !== itemIndex)
        fail("typed reason coordinate differs from output coordinate");
    } else if (
      itemIndex < 0n ||
      !isReasonAfterOutputNonCanonical(reason, itemIndex, false)
    ) {
      fail("typed rejection reason is not OutputNonCanonical");
    }
  } else if (
    subject.direction !== PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE ||
    subject.rejection_reason !== null
  ) {
    fail("direction/reason polarity is invalid");
  } else if (itemIndex < 0n || itemIndex > BigInt(Number.MAX_SAFE_INTEGER)) {
    // An acceptance binds an output field 2 holds.
    fail("output index is invalid");
  }
  return Object.freeze({ subject, fieldIndex, itemIndex });
};

export type TransactionOutputEvidence = TransactionOutputFinding & {
  readonly fieldPreimageHex: string;
  readonly fieldCommitmentHex: string;
  readonly itemHex: string;
  readonly itemLength: number;
  readonly itemHash: string;
  readonly chunkHashes: readonly string[];
  readonly carriage: "Inline" | "RawUtxo" | "Certified";
  /** The output is canonical: its envelope and, if it has one, its datum. */
  readonly canonical: boolean;
  /** The envelope scan alone reached its canonical terminal. */
  readonly envelopeCanonical: boolean;
  readonly scanControls: readonly MidgardLedgerOutputScanControl[];
  /** The datum steps after a canonical envelope with an inline datum. */
  readonly datumPlan: TransactionOutputDatumPlan | null;
  readonly decisiveFaultHolds: boolean;
  /**
   * The rejection names an output field 2 does not have. Step 02 then reads
   * the field's count instead of an item and hands over to step 04.
   */
  readonly absent: boolean;
};

/** Use the exact proof machine for both verdicts and evidence. Only the
 * latter needs to keep the controls leading to the terminal or refusal. */
export const transactionOutputTerminal = (
  item: Buffer,
  controls?: MidgardLedgerOutputScanControl[],
): MidgardLedgerOutputScanControl | undefined => {
  let control = initialMidgardLedgerOutputScanControl();
  controls?.push(control);
  for (let step = 0; step <= item.length + 32; step += 1) {
    const finished = finishMidgardLedgerOutputScan({
      control,
      totalLength: item.length,
    });
    if (finished !== null) {
      controls?.push(finished);
      return finished;
    }
    const chunkStart = Math.floor(control.cursor / 4_095) * 4_095;
    const next = advanceMidgardLedgerOutputScan({
      control,
      totalLength: item.length,
      window: item.subarray(chunkStart, chunkStart + 8_190),
      windowOffset: control.cursor - chunkStart,
    });
    if (next === null) return undefined;
    controls?.push(next);
    if (next.stage === MidgardLedgerOutputScanStages.Terminal) return next;
    control = next;
  }
  return fail("output scan exceeded its strict progress bound");
};

export const deriveTransactionOutputScan = (item: Buffer) => {
  const controls: MidgardLedgerOutputScanControl[] = [];
  const terminal = transactionOutputTerminal(item, controls);
  return Object.freeze({
    canonical: terminal !== undefined,
    controls: Object.freeze(controls),
  });
};

const outputDatumPlan = (
  item: Buffer,
  terminal: MidgardLedgerOutputScanControl,
): TransactionOutputDatumPlan | null =>
  terminal.datumOffset >= 0
    ? planTransactionOutputDatum({
        item,
        datumOffset: terminal.datumOffset,
        datumLength: terminal.datumLength,
      })
    : null;

/** The `canonical` verdict of the evidence below, for a scan of outputs that
 * keeps none of it. */
export const transactionOutputCanonical = (item: Buffer): boolean => {
  const terminal = transactionOutputTerminal(item);
  return (
    terminal !== undefined &&
    (outputDatumPlan(item, terminal)?.canonical ?? true)
  );
};

export const prepareTransactionOutputEvidence = ({
  finding: rawFinding,
  fieldPreimage,
  committedFieldHashHex,
}: {
  readonly finding: TransactionOutputFinding;
  readonly fieldPreimage: Uint8Array;
  readonly committedFieldHashHex: string;
}): TransactionOutputEvidence => {
  const finding = classifyTransactionOutputFinding(rawFinding);
  const actualCommitment =
    midgardFieldCommitment(fieldPreimage).toString("hex");
  if (actualCommitment !== committedFieldHashHex)
    fail("field commitment differs");
  const item = claimedItem(
    decodeMidgardFieldPreimage(fieldPreimage),
    finding.itemIndex,
  );
  if (item === undefined) {
    // Canonical validation reads no output at a position field 2 lacks, so
    // only a rejection naming one is wrong.
    if (finding.subject.direction !== PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION)
      fail("output coordinate is outside field 2");
    return Object.freeze({
      ...finding,
      fieldPreimageHex: Buffer.from(fieldPreimage).toString("hex"),
      fieldCommitmentHex: actualCommitment,
      itemHex: "",
      itemLength: 0,
      itemHash: "",
      chunkHashes: Object.freeze([]),
      carriage: selectMidgardFieldCarriageTier(fieldPreimage.length),
      canonical: true,
      envelopeCanonical: true,
      scanControls: Object.freeze([initialMidgardLedgerOutputScanControl()]),
      datumPlan: null,
      decisiveFaultHolds: false,
      absent: true,
    });
  }
  if (item.length > TRANSACTION_OUTPUT_NON_CANONICAL_MAX_OUTPUT_BYTES)
    fail("output item belongs to fieldItemWidthIllegal");
  const scan = deriveTransactionOutputScan(item);
  const datumPlan = scan.canonical
    ? outputDatumPlan(item, scan.controls.at(-1)!)
    : null;
  const canonical = scan.canonical && (datumPlan?.canonical ?? true);
  return Object.freeze({
    ...finding,
    fieldPreimageHex: Buffer.from(fieldPreimage).toString("hex"),
    fieldCommitmentHex: actualCommitment,
    itemHex: item.toString("hex"),
    itemLength: item.length,
    itemHash: computeHash32(item).toString("hex"),
    chunkHashes: Object.freeze(
      Array.from({ length: Math.ceil(item.length / 4_095) }, (_, index) =>
        computeHash32(
          item.subarray(index * 4_095, (index + 1) * 4_095),
        ).toString("hex"),
      ),
    ),
    carriage: selectMidgardFieldCarriageTier(fieldPreimage.length),
    canonical,
    envelopeCanonical: scan.canonical,
    scanControls: scan.controls,
    datumPlan,
    decisiveFaultHolds: !canonical,
    absent: false,
  });
};

export const transactionOutputEvidenceCloses = (
  evidence: TransactionOutputEvidence,
): boolean => {
  const { subject } = evidence;
  if (!verdictSubjectIsCanonical(subject)) return false;
  if (subject.direction === PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE) {
    return terminalVerdictContradiction(subject, !evidence.canonical);
  }
  const reason = subject.rejection_reason;
  if (reason === null) return false;
  if (
    typeof reason !== "string" &&
    "OutputNonCanonical" in reason &&
    reason.OutputNonCanonical.output_index === evidence.itemIndex
  ) {
    return terminalVerdictContradiction(subject, !evidence.canonical);
  }
  return (
    !evidence.absent &&
    !evidence.canonical &&
    isReasonAfterOutputNonCanonical(reason, evidence.itemIndex, false)
  );
};

export const TransactionOutputVerdictSubjectSchema = VerdictSubjectSchema;
export const TransactionOutputBoundOutputSchema = Data.Object({
  subject: TransactionOutputVerdictSubjectSchema,
  output_index: Data.Integer(),
});

export { outputReferenceScriptControlData as transactionOutputScanControlData } from "../output-reference-script-decoding/output-reference-script-decoding.step-state.js";

export const TRANSACTION_OUTPUT_NON_CANONICAL_STAGES = [
  "none",
  "step01",
  "step02",
  "step03",
  "step03Datum",
  "step04",
  "proven",
  "removed",
  "cancelled",
] as const;
export type TransactionOutputStage =
  (typeof TRANSACTION_OUTPUT_NON_CANONICAL_STAGES)[number];
