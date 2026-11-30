import { initialMidgardLedgerOutputScanControl } from "@al-ft/midgard-core";
import { computeHash32 } from "@al-ft/midgard-core/codec/hash";
import {
  forcedLeafMembershipV1,
  type ForcedTransactionSourceMembershipProof,
  type Header,
  OutputReference,
  type RootMembershipProof,
} from "@al-ft/midgard-sdk/core";
import {
  forcedVerdictSubject,
  type VerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";
import { type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";

import {
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../../src/linear-fault-family.js";
import type { ResolvedProverSigner } from "../../src/runtime.js";
import type { TransactionOutputNonCanonicalContracts } from "../../src/transaction-output-non-canonical/contracts.js";
import {
  TransactionOutputStep01RedeemerSchema,
  TransactionOutputStep02DatumSchema,
  TransactionOutputStep03DatumSchema,
  TransactionOutputStep04DatumSchema,
} from "../../src/transaction-output-non-canonical/schemas.js";
import {
  type TransactionOutputEvidence,
  transactionOutputScanControlData,
} from "../../src/transaction-output-non-canonical/transaction-output-non-canonical.js";
import { continueRaw, datumOf } from "./emulator/raw-forced-step-01.js";

export const FAMILY = "transaction-output-non-canonical";

export const TRANSACTION_OUTPUT_SCAN_CHUNK_BYTES = 4_095;

export const TRANSACTION_OUTPUT_SCAN_WINDOW_BYTES = 8_190;

const OUTPUT_HEAD = Buffer.from(
  "a300581d601111111111111111111111111111111111111111111111111111111101821a004c4b40a002",
  "hex",
);

const DATA_BYTES_CHUNK = 64;

/**
 * Canonical Data of exactly `length` bytes: an indefinite list holding one
 * chunked byte string of zeros, then integer zeros to pad, so a large datum
 * stays a few hundred nodes.
 */
export const canonicalDatumOfLength = (length: number): Buffer => {
  const chunkBytes = DATA_BYTES_CHUNK + 2;
  const chunks =
    length - 4 >= 2 * chunkBytes ? Math.floor((length - 4) / chunkBytes) : 0;
  const padding = length - 2 - (chunks === 0 ? 0 : 2 + chunks * chunkBytes);
  if (padding < (chunks === 0 ? 1 : 0))
    throw new Error("canonical datum is too short");
  const bytes =
    chunks === 0
      ? Buffer.alloc(0)
      : Buffer.concat([
          Buffer.from([0x5f]),
          ...Array.from({ length: chunks }, () =>
            Buffer.concat([
              Buffer.from([0x58, DATA_BYTES_CHUNK]),
              Buffer.alloc(DATA_BYTES_CHUNK),
            ]),
          ),
          Buffer.from([0xff]),
        ]);
  return Buffer.concat([
    Buffer.from([0x9f]),
    bytes,
    Buffer.alloc(padding),
    Buffer.from([0xff]),
  ]);
};

/** The selector's output shape carrying `datum` verbatim as its inline datum. */
export const outputWithInlineDatum = (datum: Buffer): Buffer => {
  if (datum.length === 0 || datum.length > 0xffff)
    throw new Error("inline datum is outside the two-byte length form");
  // The byte-string head takes its shortest form.
  const header =
    datum.length < 24
      ? Buffer.from([0x40 | datum.length])
      : datum.length < 0x100
        ? Buffer.from([0x58, datum.length])
        : Buffer.from([0x59, datum.length >> 8, datum.length & 0xff]);
  return Buffer.concat([OUTPUT_HEAD, header, datum]);
};

/** The output shape the rule's own maximum selector scans, sized to `total` bytes, with a canonical datum. */
export const canonicalOutputOfLength = (total: number): Buffer => {
  const output = outputWithInlineDatum(
    canonicalDatumOfLength(total - OUTPUT_HEAD.length - 3),
  );
  if (output.length !== total)
    throw new Error("canonical output sizing drifted");
  return output;
};

/** The rule selectors' malformed twin: a leading `b8` tag where the output map must start. */
export const MALFORMED_OUTPUT = Buffer.from(
  "b80200581d601111111111111111111111111111111111111111111111111111111101821a004c4b40a0",
  "hex",
);

export type Common = Readonly<{
  lucid: LucidEvolution;
  contracts: TransactionOutputNonCanonicalContracts;
  categoryId: string;
  signer: ResolvedProverSigner;
  threadOutRef: string;
  referenceScriptUtxo: UTxO;
}>;

export type OutputScanStateData = ReturnType<typeof scanStateOf>;

/** The step-03/04 thread state at trace position `controlIndex` with the given outcome. */
export const scanStateOf = (
  evidence: TransactionOutputEvidence,
  controlIndex: number,
  outcome: bigint,
) => ({
  subject: evidence.subject,
  output_index: BigInt(evidence.itemIndex),
  item_length: BigInt(evidence.itemLength),
  item_hash: evidence.itemHash,
  chunk_hashes: evidence.chunkHashes,
  control: transactionOutputScanControlData(
    evidence.scanControls[controlIndex]!,
  ),
  outcome,
});

/** The initial scan state over raw item bytes, computed without the family's off-chain width guard. */
export const initialScanStateOfItem = ({
  subject,
  itemIndex,
  item,
}: {
  readonly subject: VerdictSubject;
  readonly itemIndex: number;
  readonly item: Buffer;
}) => ({
  subject,
  output_index: BigInt(itemIndex),
  item_length: BigInt(item.length),
  item_hash: computeHash32(item).toString("hex"),
  chunk_hashes: Array.from(
    { length: Math.ceil(item.length / TRANSACTION_OUTPUT_SCAN_CHUNK_BYTES) },
    (_, index) =>
      computeHash32(
        item.subarray(
          index * TRANSACTION_OUTPUT_SCAN_CHUNK_BYTES,
          (index + 1) * TRANSACTION_OUTPUT_SCAN_CHUNK_BYTES,
        ),
      ).toString("hex"),
  ),
  control: transactionOutputScanControlData(
    initialMidgardLedgerOutputScanControl(),
  ),
  outcome: 0n,
});

/** The scan window the step-03 builder derives for a checkpoint at `cursor`/`stage`. */
export const scanWindowAt = (
  item: Buffer,
  control: { readonly cursor: bigint; readonly stage: bigint },
): Buffer => {
  const chunkStart =
    Math.floor(Number(control.cursor) / TRANSACTION_OUTPUT_SCAN_CHUNK_BYTES) *
    TRANSACTION_OUTPUT_SCAN_CHUNK_BYTES;
  return item.subarray(
    chunkStart,
    chunkStart +
      (control.stage <= 4n
        ? TRANSACTION_OUTPUT_SCAN_WINDOW_BYTES
        : TRANSACTION_OUTPUT_SCAN_CHUNK_BYTES),
  );
};

export const readOutputScanState = async (common: Common, stepIndex: 2 | 4) => {
  const { threadUtxo } = await requireLinearFaultThreadUtxo({
    lucid: common.lucid,
    contracts: common.contracts,
    categoryId: common.categoryId,
    family: FAMILY,
    stepIndex,
    threadOutRef: common.threadOutRef,
  });
  return requireLinearFaultStepState<{
    subject: unknown;
    output_index: bigint;
    item_length: bigint;
    item_hash: string;
    chunk_hashes: readonly string[];
    control: { readonly cursor: bigint; readonly stage: bigint };
    outcome: bigint;
  }>({
    threadUtxo,
    signer: common.signer,
    schema: (stepIndex === 2
      ? TransactionOutputStep03DatumSchema
      : TransactionOutputStep04DatumSchema) as never,
    family: FAMILY,
    stepIndex,
  });
};

/** Step 01 with authenticated source evidence and caller-selected output subject/coordinates. */
export const submitOutputStep01ForcedRaw = async ({
  header,
  membership,
  outputIndex,
  boundIndex = outputIndex,
  boundSubjectDirection,
  ...common
}: Common & {
  readonly header: Header;
  readonly membership: RootMembershipProof<OutputReference, unknown>;
  /** The redeemer's output coordinate. */
  readonly outputIndex: bigint;
  /** The coordinate the next thread state claims; defaults to the redeemer's. */
  readonly boundIndex?: bigint;
  /** Test-only successor subject forgery; absent from the source redeemer. */
  readonly boundSubjectDirection?: bigint;
}) => {
  const leaf = membership.value as {
    readonly tx_id: string;
    readonly verdict: "ForcedTxValid" | { ForcedTxInvalid: { reason: never } };
  };
  const subject = {
    ...forcedVerdictSubject({
      transactionId: leaf.tx_id,
      sourceKey: membership.key,
      rejectionReason:
        leaf.verdict === "ForcedTxValid"
          ? null
          : leaf.verdict.ForcedTxInvalid.reason,
    }),
    ...(boundSubjectDirection === undefined
      ? {}
      : { direction: boundSubjectDirection, rejection_reason: null }),
  };
  return await continueRaw({
    family: FAMILY,
    common,
    stepIndex: 0,
    nextAddress: common.contracts.steps[1].spendingScriptAddress,
    nextDatum: datumOf(
      common,
      { subject, output_index: boundIndex },
      TransactionOutputStep02DatumSchema,
    ),
    redeemerSchema: TransactionOutputStep01RedeemerSchema,
    args: (input_index, output_index) => ({
      source: {
        ForcedSource: {
          input_index,
          output_index,
          header,
          membership: forcedLeafMembershipV1(
            membership as ForcedTransactionSourceMembershipProof,
          ),
        },
      },
      output_index: outputIndex,
    }),
  });
};
