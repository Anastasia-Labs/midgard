import {
  advanceMidgardLedgerOutputScan,
  buildMidgardBoundedItem,
  computeHash32,
  finishMidgardLedgerOutputScan,
  initialMidgardLedgerOutputScanControl,
  type MidgardLedgerOutputScanControl,
  MidgardLedgerOutputScanStages,
  selectMidgardFieldCarriageTier,
} from "@al-ft/midgard-core";
import type { VerdictSubject } from "@al-ft/midgard-sdk/fraud-proof";

export const absentOutputCommitmentHex = (): string =>
  buildMidgardBoundedItem({
    fieldIndex: 2,
    itemIndex: 0,
    bytes: Buffer.alloc(0),
  }).commitment.toString("hex");

export const outputChunkHashesOf = (output: Buffer): readonly string[] =>
  Object.freeze(
    Array.from({ length: Math.ceil(output.length / 4_095) }, (_, index) =>
      computeHash32(
        output.subarray(index * 4_095, (index + 1) * 4_095),
      ).toString("hex"),
    ),
  );

export const buildNoFaultEvidenceBase = ({
  subject,
  outputIndex,
  accusedClass,
  canonicalTransactionCbor,
  field,
  outputBytes,
  includeEmptyHash,
}: {
  readonly subject: VerdictSubject;
  readonly outputIndex: bigint;
  readonly accusedClass: bigint;
  readonly canonicalTransactionCbor: Uint8Array;
  readonly field: Uint8Array;
  readonly outputBytes: Buffer;
  readonly includeEmptyHash: boolean;
}) => ({
  subject,
  outputIndex,
  canonicalTransactionCborHex: Buffer.from(canonicalTransactionCbor).toString(
    "hex",
  ),
  outputFieldPreimageHex: Buffer.from(field).toString("hex"),
  outputCborHex: outputBytes.toString("hex"),
  outputLength: outputBytes.length,
  outputHashHex:
    !includeEmptyHash && outputBytes.length === 0
      ? ""
      : computeHash32(outputBytes).toString("hex"),
  outputChunkHashes: Object.freeze([] as readonly string[]),
  outputScanControls: Object.freeze(
    [] as readonly MidgardLedgerOutputScanControl[],
  ),
  referenceScriptItemHex: "",
  // The closed state commits an empty item at position 0, as
  // `rule.absent_output_state_v1` does.
  referenceScriptItemCommitmentHex: absentOutputCommitmentHex(),
  resultClass: -2 as const,
  accusedClass,
  carriage: selectMidgardFieldCarriageTier(field.length),
  chunkProofCount: 0,
  initialControlCbor: "",
});

/**
 * Replays the ledger output scan up to the last reachable control before
 * `step_03` hits `PNothing` (Dir-B non-canonical exit with `outcome = 2`).
 */
export const deriveNonCanonicalOutputScanControls = (
  output: Buffer,
): readonly MidgardLedgerOutputScanControl[] => {
  const controls: MidgardLedgerOutputScanControl[] = [];
  let control = initialMidgardLedgerOutputScanControl();
  controls.push(control);
  for (let step = 0; step <= output.length + 32; step += 1) {
    if (
      control.stage === MidgardLedgerOutputScanStages.OptionalField &&
      control.cursor === output.length
    ) {
      const finished = finishMidgardLedgerOutputScan({
        control,
        totalLength: output.length,
      });
      if (finished !== null) controls.push(finished);
      break;
    }
    if (control.cursor >= output.length) break;
    const chunkStart = Math.floor(control.cursor / 4_095) * 4_095;
    const next = advanceMidgardLedgerOutputScan({
      control,
      totalLength: output.length,
      window: output.subarray(
        chunkStart,
        chunkStart +
          (control.stage <= MidgardLedgerOutputScanStages.OptionalField
            ? 8_190
            : 4_095),
      ),
      windowOffset: control.cursor - chunkStart,
    });
    if (next === null) break;
    controls.push(next);
    if (next.stage === MidgardLedgerOutputScanStages.Terminal) break;
    control = next;
  }
  return Object.freeze(controls);
};
