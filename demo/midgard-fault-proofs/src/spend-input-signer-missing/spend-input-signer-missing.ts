import {
  buildMidgardBoundedItem,
  decodeMidgardAddressBytes,
  decodeMidgardAddressWitnessFieldPreimage,
  decodeMidgardFieldPreimage,
  decodeMidgardInputFieldPreimage,
  decodeMidgardLedgerOutputCommitment,
  decodeMidgardSpendInputItem,
  decodeMidgardTxOutput,
  deriveMidgardNativeTxFaultEvidenceMaterial,
  selectMidgardFieldCarriageTier,
} from "@al-ft/midgard-core";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import {
  type EventKey,
  Proof,
  type TransitionStep,
} from "@al-ft/midgard-sdk/core";
import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
  PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE,
  PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION,
  type VerdictSubject,
  verdictSubjectIsCanonical,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

import {
  ledgerBeforeTraceStep,
  readingLedger,
} from "../event-ledger.ledger.js";
import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import { claimedItem } from "../evidence/claimed-coordinate.js";
import { ledgerEntryLeaf } from "../ledger-at.js";
import type { Ledger } from "../ledger-store/index.js";
import type { AuthenticatedPriorLedgerOutput } from "../resolved-output-non-canonical/resolved-output-non-canonical.js";
import {
  type SignerWitnessScanEvidence,
  signerWitnessVerdictCloses,
} from "../signer-witness-scan/evidence.js";
import { scanSignerWitnesses } from "../signer-witness-scan/signer-witness-scan.js";
import { eventKeyFingerprint } from "../transition-trace/reconstruct.transition-trace-reconstruction.js";

export const SPEND_INPUT_SIGNER_MISSING_CATEGORY =
  "spendInputSignerMissing" as const;
export const SPEND_INPUT_SIGNER_MISSING_ID = "00000027" as const;
export const SPEND_INPUT_SIGNER_MAX_WITNESSES = 318;

const fail = (message: string): never => {
  throw new Error(`${SPEND_INPUT_SIGNER_MISSING_CATEGORY}: ${message}`);
};

const nonNegativeIndex = (value: bigint, label: string): bigint => {
  if (typeof value !== "bigint" || value < 0n)
    return fail(`${label} is invalid`);
  return value;
};

export type SpendInputSignerMissingFinding = Readonly<{
  subject: VerdictSubject;
  /** The claimed position, unbounded like the on-chain coordinate. */
  inputIndex: bigint;
}>;

/**
 * Which physical route step 02 takes. Canonical validation consults the
 * signer frontier only for a resolved pub-key spend input at a position its
 * cursor visits (`input_signer_authorization`); a script credential is
 * authorized with no signer and a negative position or one past the field-0
 * count is never evaluated, so a forced rejection citing either is wrong
 * without any witness and step 02 writes the terminal verdict directly.
 */
export type SpendInputSignerMissingRoute =
  | "witness_scan"
  | "script_credential"
  | "coordinate_out_of_range";

export type SpendInputSignerMissingEvidence = SpendInputSignerMissingFinding &
  SignerWitnessScanEvidence &
  Readonly<{
    canonicalTransactionCborHex: string;
    inputFieldPreimageHex: string;
    /** The ledger root before the subject's own event, which the thread's
     * pre-state step opens from the challenged header's transition trace. */
    priorRoot: string;
    route: SpendInputSignerMissingRoute;
    /**
     * Absent only when the coordinate is negative or past the field-0
     * count.
     */
    resolved?: AuthenticatedPriorLedgerOutput;
    inputCarriage: "Inline" | "RawUtxo" | "Certified";
    witnessCarriage: "Inline" | "RawUtxo" | "Certified";
  }>;

/** Narrows in-range evidence to the resolved prior-ledger output step 02 proves. */
export const requireSpendInputSignerResolvedOutput = (
  evidence: SpendInputSignerMissingEvidence,
): AuthenticatedPriorLedgerOutput => {
  if (evidence.resolved === undefined)
    return fail("evidence carries no resolved prior-ledger output");
  return evidence.resolved;
};

/** Narrows scan-route evidence to the credential the scan steps consume. */
export const requireSpendInputSignerScanEvidence = (
  evidence: SpendInputSignerMissingEvidence,
): Readonly<{
  resolved: AuthenticatedPriorLedgerOutput;
  paymentCredentialHex: string;
}> => {
  if (
    evidence.route !== "witness_scan" ||
    evidence.paymentCredentialHex === undefined
  )
    return fail("evidence does not take the witness-scan route");
  return {
    resolved: requireSpendInputSignerResolvedOutput(evidence),
    paymentCredentialHex: evidence.paymentCredentialHex,
  };
};

const exactForcedInputIndex = (subject: VerdictSubject): bigint => {
  const reason = subject.rejection_reason;
  if (
    reason === null ||
    typeof reason === "string" ||
    !("SpendInputSignerMissing" in reason)
  )
    return fail("forced subject has the wrong typed rejection reason");
  return reason.SpendInputSignerMissing.input_index;
};

export const classifySpendInputSignerMissingFinding = ({
  subject,
  inputIndex,
}: SpendInputSignerMissingFinding): void => {
  if (!verdictSubjectIsCanonical(subject))
    return fail("subject is not canonical");
  // A negative coordinate names no input: only a forced rejection can cite
  // one, and step 02 answers it on the out-of-range route.
  if (subject.direction === PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION) {
    if (exactForcedInputIndex(subject) !== inputIndex)
      return fail("reason input coordinate was substituted");
    return;
  }
  if (
    subject.direction !== PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE ||
    subject.rejection_reason !== null
  )
    return fail("subject polarity is invalid");
  nonNegativeIndex(inputIndex, "input coordinate");
};

/** A direct route contradicts only a wrongful forced rejection. */
const directRoute = (
  subject: VerdictSubject,
  route: Exclude<SpendInputSignerMissingRoute, "witness_scan">,
  reason: string,
): SpendInputSignerMissingRoute =>
  subject.direction === PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION
    ? route
    : fail(reason);

export const prepareSpendInputSignerMissingEvidence = ({
  subject,
  inputIndex,
  canonicalTransactionCbor,
  resolved,
  priorRoot = resolved?.priorRoot,
}: SpendInputSignerMissingFinding & {
  readonly canonicalTransactionCbor: Uint8Array;
  /** Required for an in-range coordinate; absent for any other. */
  readonly resolved?: AuthenticatedPriorLedgerOutput;
  /** Defaults to `resolved.priorRoot`; required when `resolved` is absent. */
  readonly priorRoot?: string;
}): SpendInputSignerMissingEvidence => {
  classifySpendInputSignerMissingFinding({ subject, inputIndex });
  if (priorRoot === undefined) return fail("prior-ledger root is required");
  if (resolved !== undefined && resolved.priorRoot !== priorRoot)
    return fail("resolved prior-ledger output names another root");
  const material = (
    subject.source_kind === 1n
      ? deriveMidgardForcedTxFaultEvidenceMaterial
      : deriveMidgardNativeTxFaultEvidenceMaterial
  )(canonicalTransactionCbor);
  if (material.transactionId.toString("hex") !== subject.transaction_id)
    return fail("transaction identity was substituted");
  const witnessPreimage = material.fieldPreimages[7]!;
  // The aggregate field bound is this family's adjacent consensus bound on
  // every route: a transaction past it is never a subject.
  const witnesses = decodeMidgardAddressWitnessFieldPreimage(witnessPreimage);
  if (witnesses.length > SPEND_INPUT_SIGNER_MAX_WITNESSES)
    return fail("address-witness frontier exceeds the canonical maximum");
  const common = {
    subject,
    inputIndex,
    canonicalTransactionCborHex: Buffer.from(canonicalTransactionCbor).toString(
      "hex",
    ),
    inputFieldPreimageHex: material.fieldPreimages[0]!.toString("hex"),
    addressWitnessFieldPreimageHex: witnessPreimage.toString("hex"),
    witnessSetHashHex:
      material.compact.transactionWitnessSetHash.toString("hex"),
    priorRoot,
    inputCarriage: selectMidgardFieldCarriageTier(
      material.fieldPreimages[0]!.length,
    ),
    witnessCarriage: selectMidgardFieldCarriageTier(witnessPreimage.length),
  } as const;
  const direct = (
    route: Exclude<SpendInputSignerMissingRoute, "witness_scan">,
  ): SpendInputSignerMissingEvidence => {
    // No signer is required, so no scan runs: the verdict step 02 writes is
    // `signer_required = False, signer_present = False` by construction.
    const evidence: SpendInputSignerMissingEvidence = Object.freeze({
      ...common,
      route,
      signerRequired: false,
      ...(resolved === undefined ? {} : { resolved }),
      signerPresent: false,
      checkpoints: Object.freeze([]),
    });
    if (!signerWitnessVerdictCloses(evidence))
      return fail(
        "authenticated signer state agrees with the operator verdict",
      );
    return evidence;
  };
  const selected = claimedItem(
    decodeMidgardInputFieldPreimage(material.fieldPreimages[0]!),
    inputIndex,
  );
  if (selected === undefined) {
    directRoute(
      subject,
      "coordinate_out_of_range",
      "input coordinate is out of range",
    );
    return direct("coordinate_out_of_range");
  }
  if (resolved === undefined)
    return fail("resolved prior-ledger output is required in range");
  if (
    Buffer.from(selected.txId).toString("hex") !== resolved.transactionId ||
    selected.outputIndex !== resolved.outputIndex
  )
    return fail("resolved out-ref differs from the authenticated spend item");
  const descriptor = decodeMidgardLedgerOutputCommitment(
    Buffer.from(resolved.descriptorCborHex, "hex"),
  );
  const outputCbor = Buffer.from(resolved.outputCborHex, "hex");
  const item = buildMidgardBoundedItem({
    fieldIndex: 2,
    itemIndex: resolved.outputIndex,
    bytes: outputCbor,
  });
  if (
    descriptor.outputIndex !== resolved.outputIndex ||
    descriptor.totalLength !== outputCbor.length ||
    !descriptor.itemCommitment.equals(item.commitment)
  )
    return fail("prior-ledger descriptor does not bind the resolved output");
  const output = decodeMidgardTxOutput(outputCbor);
  const address = decodeMidgardAddressBytes(output.address);
  if (address.paymentCredential.kind !== "PubKey") {
    directRoute(
      subject,
      "script_credential",
      "selected spend input is not key locked",
    );
    return direct("script_credential");
  }
  const paymentCredentialHex = address.paymentCredential.hash.toString("hex");
  const scan = scanSignerWitnesses({
    transactionId: subject.transaction_id,
    witnesses,
    paymentCredentialHex,
  });
  const evidence: SpendInputSignerMissingEvidence = Object.freeze({
    ...common,
    route: "witness_scan",
    signerRequired: true,
    resolved,
    paymentCredentialHex,
    signerPresent: scan.signerPresent,
    checkpoints: scan.checkpoints,
  });
  if (!signerWitnessVerdictCloses(evidence))
    return fail("authenticated signer state agrees with the operator verdict");
  return evidence;
};

/** One transaction event of the block with the spend coordinates the replay
 * inspects in it: every input of an accepted transaction, or the input a
 * forced rejection for this reason cites. */
export type SpendInputSignerReplayEvent = Readonly<{
  subject: VerdictSubject;
  eventKey: EventKey;
  transactionCbor: Uint8Array;
  inputIndexes: readonly bigint[];
}>;

/** Every accepted transaction, and every forced leaf carrying exactly this
 * typed reason. */
export const spendInputSignerReplayEvents = (
  block: CanonicalBlockEvidence,
): readonly SpendInputSignerReplayEvent[] => {
  const events: SpendInputSignerReplayEvent[] = [];
  block.transactions.forEach((transaction) => {
    const bytes = Buffer.from(transaction.txCbor, "hex");
    const material = deriveMidgardNativeTxFaultEvidenceMaterial(bytes);
    const transactionId = material.transactionId.toString("hex");
    events.push({
      subject: acceptedVerdictSubject(transactionId),
      eventKey: { L2TransactionEventKey: { tx_id: transactionId } },
      transactionCbor: bytes,
      inputIndexes: decodeMidgardFieldPreimage(material.fieldPreimages[0]!).map(
        (_input, inputIndex) => BigInt(inputIndex),
      ),
    });
  });
  block.reconstruction.forcedTransactions.forEach((transaction) => {
    if (transaction.value.verdict === "ForcedTxValid") return;
    const reason = transaction.value.verdict.ForcedTxInvalid.reason;
    if (typeof reason === "string" || !("SpendInputSignerMissing" in reason))
      return;
    events.push({
      subject: forcedVerdictSubject({
        transactionId: transaction.value.tx_id,
        sourceKey: transaction.key,
        rejectionReason: reason,
      }),
      eventKey: { ForcedTransactionEventKey: { tx_order_id: transaction.key } },
      transactionCbor: transaction.fullTransactionCbor,
      inputIndexes: [reason.SpendInputSignerMissing.input_index],
    });
  });
  return Object.freeze(events);
};

/** The authenticated transition step that applies `eventKey`. */
const eventStep = (
  block: CanonicalBlockEvidence,
  eventKey: EventKey,
): TransitionStep => {
  const mapped = block.reconstruction.eventToStepByFingerprint.get(
    eventKeyFingerprint(eventKey),
  )?.value;
  const step =
    mapped === undefined
      ? undefined
      : block.reconstruction.traceByStepIndex.get(mapped.step_index)?.value;
  if (
    mapped === undefined ||
    step === undefined ||
    step.step_index !== mapped.step_index ||
    eventKeyFingerprint(step.event_key) !== eventKeyFingerprint(eventKey)
  )
    return fail("authenticated event has no transition-step mapping");
  return step;
};

/**
 * The findings of one transaction event. Each spend input resolves against
 * the ledger before the event's own step, so an output an earlier event of
 * the block created resolves and one an earlier event spent does not. An
 * input that ledger lacks names no fault of this family, in either
 * direction: whether the transaction may spend it is the input-existence
 * family's question. A step the walk cannot apply is a replay prerequisite
 * at that step's event.
 */
export const detectSpendInputSignerMissingEvent = async ({
  block,
  predecessor,
  event,
}: {
  readonly block: CanonicalBlockEvidence;
  readonly predecessor: Ledger | undefined;
  readonly event: SpendInputSignerReplayEvent;
}): Promise<readonly SpendInputSignerMissingEvidence[]> => {
  const step = eventStep(block, event.eventKey);
  const material = (
    event.subject.source_kind === 1n
      ? deriveMidgardForcedTxFaultEvidenceMaterial
      : deriveMidgardNativeTxFaultEvidenceMaterial
  )(event.transactionCbor);
  const items = decodeMidgardFieldPreimage(material.fieldPreimages[0]!);
  let ledger: Ledger | undefined;
  const detections: SpendInputSignerMissingEvidence[] = [];
  for (const inputIndex of event.inputIndexes) {
    const selected = claimedItem(items, inputIndex);
    let resolved: AuthenticatedPriorLedgerOutput | undefined;
    if (selected !== undefined) {
      ledger ??= await ledgerBeforeTraceStep(
        block.reconstruction,
        step.step_index,
        predecessor,
      );
      const entry = await readingLedger(
        SPEND_INPUT_SIGNER_MISSING_CATEGORY,
        async () =>
          (await ledger!.read([selected])).get(selected.toString("hex")),
      );
      const output = entry?.output;
      if (output === undefined) continue;
      const { leaf: descriptor } = ledgerEntryLeaf(
        { outRef: selected, output },
        SPEND_INPUT_SIGNER_MISSING_CATEGORY,
      );
      const { txId, outputIndex } = decodeMidgardSpendInputItem(selected);
      const membershipProofCborHex = (
        await readingLedger(SPEND_INPUT_SIGNER_MISSING_CATEGORY, entry!.proof)
      ).toString("hex");
      resolved = {
        priorRoot: ledger.root,
        transactionId: Buffer.from(txId).toString("hex"),
        outputIndex,
        descriptorCborHex: descriptor.toString("hex"),
        outputCborHex: output.toString("hex"),
        membershipProofCborHex,
        membershipProof: Data.from(membershipProofCborHex, Proof),
      };
    }
    try {
      detections.push(
        prepareSpendInputSignerMissingEvidence({
          subject: event.subject,
          inputIndex,
          canonicalTransactionCbor: event.transactionCbor,
          ...(resolved === undefined ? {} : { resolved }),
          priorRoot: step.pre_utxos_root,
        }),
      );
    } catch (cause) {
      // An accepted script-locked input needs no signer and is not a fault;
      // the forced direction never reaches that refusal because the direct
      // route classifies such a coordinate instead.
      if (
        cause instanceof Error &&
        (cause.message.endsWith(
          "authenticated signer state agrees with the operator verdict",
        ) ||
          cause.message.endsWith("selected spend input is not key locked"))
      )
        continue;
      throw cause;
    }
  }
  return detections;
};

/** Package-owned exhaustive route over every event of
 * `spendInputSignerReplayEvents`. `predecessor` is the classifier-admitted
 * ledger whose root is the challenged header's authenticated
 * `prevUtxosRoot`. */
export const detectSpendInputSignerMissingCompleteReplay = async ({
  block,
  predecessor,
}: {
  readonly block: CanonicalBlockEvidence;
  readonly predecessor: Ledger | undefined;
}): Promise<readonly SpendInputSignerMissingEvidence[]> => {
  const detections: SpendInputSignerMissingEvidence[] = [];
  for (const event of spendInputSignerReplayEvents(block))
    detections.push(
      ...(await detectSpendInputSignerMissingEvent({
        block,
        predecessor,
        event,
      })),
    );
  return Object.freeze(detections);
};

/** Production admission is intentionally singular: the authenticated header
 * decision identifies one concrete family invocation, never caller-selected
 * evidence from an otherwise valid block. */
export const deriveSpendInputSignerMissingEvidenceFromCompleteReplay = async (
  input: Parameters<typeof detectSpendInputSignerMissingCompleteReplay>[0],
): Promise<SpendInputSignerMissingEvidence> => {
  const detections = await detectSpendInputSignerMissingCompleteReplay(input);
  if (detections.length !== 1)
    return fail(
      `authenticated complete replay produced ${detections.length.toString()} detections; exactly one is required`,
    );
  return detections[0]!;
};
