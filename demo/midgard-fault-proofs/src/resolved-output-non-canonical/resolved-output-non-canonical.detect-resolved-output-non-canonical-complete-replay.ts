import {
  decodeMidgardFieldPreimage,
  decodeMidgardInputFieldPreimage,
  decodeMidgardSpendInputItem,
  midgardLedgerOutputProofAccepts,
} from "@al-ft/midgard-core";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import {
  type EventKey,
  Proof,
  type TransitionStep,
} from "@al-ft/midgard-sdk/core";
import {
  acceptedVerdictSubject,
  encodeProofThreadForcedSourceKey,
  forcedVerdictSubject,
  terminalVerdictContradiction,
  type VerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";
import { buildCanonicalMidgardLedgerOutputMaterial } from "@al-ft/midgard-validation/ledger-output-descriptor";
import { Data } from "@lucid-evolution/lucid";

import {
  ledgerBeforeTraceStep,
  readingLedger,
} from "../event-ledger.ledger.js";
import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import { claimedIndex } from "../evidence/claimed-coordinate.js";
import { nativeScanFields } from "../evidence/scan-transaction.js";
import { ledgerEntryLeaf } from "../ledger-at.js";
import type { Ledger } from "../ledger-store/index.js";
import { transactionVerified } from "../transaction-diagnosis.js";
import { eventKeyFingerprint } from "../transition-trace/reconstruct.transition-trace-reconstruction.js";
import {
  fail,
  prepareResolvedOutputAbsentInputEvidence,
  prepareResolvedOutputNonCanonicalEvidence,
  type ResolvedOutputCoordinate,
  type ResolvedOutputWorkflowEvidence,
} from "./resolved-output-non-canonical.prepare-resolved-output-non-canonical-evidence.js";

const EVENT_LEDGER = "resolved-output event ledger";

/** One transaction event of the block and the inputs of it the scan
 * resolves: every spend and reference input of an accepted transaction, and
 * the coordinate of a forced rejection carrying this exact reason. */
export type ResolvedOutputReplayEvent = Readonly<{
  subject: VerdictSubject;
  eventKey: EventKey;
  transactionCbor: Uint8Array;
  /** `undefined` for a rejection whose coordinate names no input. */
  coordinates: readonly ResolvedOutputCoordinate[] | undefined;
}>;

/** The step of the block's transition trace that applies `eventKey`. */
export const resolvedOutputEventStep = (
  block: CanonicalBlockEvidence,
  eventKey: EventKey,
): TransitionStep => {
  const mapped = block.reconstruction.eventToStepByFingerprint.get(
    eventKeyFingerprint(eventKey),
  )?.value;
  const step =
    mapped === undefined
      ? undefined
      : block.reconstruction.transitionTrace[Number(mapped.step_index)]?.value;
  if (
    mapped === undefined ||
    step === undefined ||
    step.step_index !== mapped.step_index ||
    eventKeyFingerprint(step.event_key) !== eventKeyFingerprint(eventKey)
  )
    return fail("authenticated event has no transition-step mapping");
  return step;
};

/** The transaction event a verdict subject names. */
export const resolvedOutputSubjectEventKey = (
  block: CanonicalBlockEvidence,
  subject: VerdictSubject,
): EventKey => {
  if (subject.source_kind === 0n)
    return { L2TransactionEventKey: { tx_id: subject.transaction_id } };
  const forced = block.reconstruction.forcedTransactions.find(
    (transaction) =>
      transaction.value.tx_id === subject.transaction_id &&
      encodeProofThreadForcedSourceKey(transaction.key).toString("hex") ===
        subject.source_key,
  );
  if (forced === undefined)
    return fail("forced subject is absent from the authenticated block");
  return { ForcedTransactionEventKey: { tx_order_id: forced.key } };
};

export const resolvedOutputReplayEvents = (
  block: CanonicalBlockEvidence,
): readonly ResolvedOutputReplayEvent[] => {
  const events: ResolvedOutputReplayEvent[] = [];
  block.transactions.forEach((transaction) => {
    if (transactionVerified(block.reconstruction, transaction.nodeTxId)) return;
    const material = nativeScanFields(transaction);
    const transactionId = material.transactionId.toString("hex");
    events.push({
      subject: acceptedVerdictSubject(transactionId),
      eventKey: { L2TransactionEventKey: { tx_id: transactionId } },
      transactionCbor: Buffer.from(material.bytes),
      coordinates: ([0, 1] as const).flatMap((sourceKind) =>
        decodeMidgardInputFieldPreimage(
          material.fieldPreimages[sourceKind]!,
        ).map((_input, inputIndex) => ({ sourceKind, inputIndex })),
      ),
    });
  });
  block.reconstruction.forcedTransactions.forEach((transaction) => {
    if (transaction.value.verdict === "ForcedTxValid") return;
    const reason = transaction.value.verdict.ForcedTxInvalid.reason;
    if (
      typeof reason === "string" ||
      !("InputSpentOutputNonCanonical" in reason)
    )
      return;
    const coordinate = reason.InputSpentOutputNonCanonical;
    const sourceKind = coordinate.source_kind;
    const inputIndex =
      sourceKind === 0n || sourceKind === 1n
        ? claimedIndex(
            coordinate.input_index,
            decodeMidgardInputFieldPreimage(
              deriveMidgardForcedTxFaultEvidenceMaterial(
                transaction.fullTransactionCbor,
              ).fieldPreimages[Number(sourceKind)]!,
            ).length,
          )
        : undefined;
    events.push({
      subject: forcedVerdictSubject({
        transactionId: transaction.value.tx_id,
        sourceKey: transaction.key,
        rejectionReason: reason,
      }),
      eventKey: { ForcedTransactionEventKey: { tx_order_id: transaction.key } },
      transactionCbor: transaction.fullTransactionCbor,
      coordinates:
        inputIndex === undefined
          ? undefined
          : [{ sourceKind: sourceKind === 0n ? 0 : 1, inputIndex }],
    });
  });
  return Object.freeze(events);
};

/** Whether the machine reads the output as canonical, by the same decoding
 * `prepareResolvedOutputNonCanonicalEvidence` applies. */
const outputIsCanonical = (outputIndex: number, outputCbor: Buffer) => {
  try {
    const { item } = buildCanonicalMidgardLedgerOutputMaterial({
      outputIndex,
      outputCbor,
    });
    return midgardLedgerOutputProofAccepts(item);
  } catch {
    return false;
  }
};

/**
 * The evidence of one transaction event: each inspected input resolves
 * against the ledger before the event's own step, so an output an earlier
 * step of the block created resolves, and one spent earlier does not. An
 * input that ledger lacks resolves no output and yields nothing here;
 * whether the transaction may spend it is the input-existence family's
 * question. A step the walk cannot apply is a replay prerequisite at that
 * step's event.
 */
export const detectResolvedOutputNonCanonicalEvent = async ({
  block,
  predecessor,
  event,
}: {
  readonly block: CanonicalBlockEvidence;
  readonly predecessor: Ledger | undefined;
  readonly event: ResolvedOutputReplayEvent;
}): Promise<readonly ResolvedOutputWorkflowEvidence[]> => {
  const step = resolvedOutputEventStep(block, event.eventKey);
  // A coordinate naming no input of the transaction resolves no output, so
  // the rejection is contradicted outright.
  if (event.coordinates === undefined)
    return [
      prepareResolvedOutputAbsentInputEvidence({
        subject: event.subject,
        canonicalTransactionCbor: event.transactionCbor,
        priorRoot: step.pre_utxos_root,
      }),
    ];
  if (event.coordinates.length === 0) return [];
  const ledger = await ledgerBeforeTraceStep(
    block.reconstruction,
    step.step_index,
    predecessor,
  );
  const material = (
    event.subject.source_kind === 1n
      ? deriveMidgardForcedTxFaultEvidenceMaterial
      : nativeScanFields
  )(event.transactionCbor);
  const inputs: Partial<Record<0 | 1, readonly Buffer[]>> = {};
  const selectedByCoordinate = event.coordinates.map((coordinate) => ({
    coordinate,
    selected: (inputs[coordinate.sourceKind] ??= decodeMidgardFieldPreimage(
      material.fieldPreimages[coordinate.sourceKind]!,
    ))[coordinate.inputIndex]!,
  }));
  const read = await readingLedger(
    EVENT_LEDGER,
    async () =>
      await ledger.read(selectedByCoordinate.map(({ selected }) => selected)),
  );
  const detections: ResolvedOutputWorkflowEvidence[] = [];
  for (const { coordinate, selected } of selectedByCoordinate) {
    const entry = read.get(selected.toString("hex"));
    const output = entry?.output;
    if (output === undefined) continue;
    const { txId, outputIndex } = decodeMidgardSpendInputItem(selected);
    if (
      !terminalVerdictContradiction(
        event.subject,
        !outputIsCanonical(outputIndex, output),
      )
    )
      continue;
    const { leaf: descriptor } = ledgerEntryLeaf(
      { outRef: selected, output },
      EVENT_LEDGER,
    );
    const membershipProofCborHex = (
      await readingLedger(EVENT_LEDGER, entry!.proof)
    ).toString("hex");
    detections.push(
      prepareResolvedOutputNonCanonicalEvidence({
        subject: event.subject,
        coordinate,
        canonicalTransactionCbor: event.transactionCbor,
        resolved: {
          priorRoot: ledger.root,
          transactionId: Buffer.from(txId).toString("hex"),
          outputIndex,
          descriptorCborHex: descriptor.toString("hex"),
          outputCborHex: output.toString("hex"),
          membershipProofCborHex,
          membershipProof: Data.from(membershipProofCborHex, Proof),
        },
      }),
    );
  }
  return detections;
};

/**
 * Package-owned complete replay route over every event of
 * `resolvedOutputReplayEvents`. `predecessor` is the classifier-admitted
 * ledger whose root is the challenged header's authenticated
 * `prevUtxosRoot`, reconstructed from retained predecessor DA; it is not an
 * operator hint.
 */
export const detectResolvedOutputNonCanonicalCompleteReplay = async ({
  block,
  predecessor,
}: {
  readonly block: CanonicalBlockEvidence;
  readonly predecessor: Ledger | undefined;
}): Promise<readonly ResolvedOutputWorkflowEvidence[]> => {
  const detections: ResolvedOutputWorkflowEvidence[] = [];
  for (const event of resolvedOutputReplayEvents(block))
    detections.push(
      ...(await detectResolvedOutputNonCanonicalEvent({
        block,
        predecessor,
        event,
      })),
    );
  return Object.freeze(detections);
};
