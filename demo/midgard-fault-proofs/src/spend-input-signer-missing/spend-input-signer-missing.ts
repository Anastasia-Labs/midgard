import {
  buildMidgardBoundedItem,
  decodeMidgardAddressBytes,
  decodeMidgardAddressWitnessFieldPreimage,
  decodeMidgardFieldPreimage,
  decodeMidgardInputFieldPreimage,
  decodeMidgardLedgerOutputCommitment,
  decodeMidgardSpendInputItem,
  decodeMidgardTxOutput,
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
import { nativeScanFields } from "../evidence/scan-transaction.js";
import { ledgerEntryLeaf } from "../ledger-at.js";
import type { Ledger, LedgerRead } from "../ledger-store/index.js";
import type { AuthenticatedPriorLedgerOutput } from "../resolved-output-non-canonical/resolved-output-non-canonical.js";
import {
  type SignerWitnessScanEvidence,
  signerWitnessVerdictCloses,
} from "../signer-witness-scan/evidence.js";
import { scanSignerWitnesses } from "../signer-witness-scan/signer-witness-scan.js";
import { eventKeyFingerprint } from "../transition-trace/reconstruct.transition-trace-reconstruction.js";
import { spendInputSignerDetectionId } from "./workflow.js";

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

/** Step 02 only scans witnesses for in-range pub-key inputs. A script
 * credential or an out-of-range coordinate directly refutes a forced
 * rejection, since neither requires a signer. */
export type SpendInputSignerMissingRoute =
  | "witness_scan"
  | "script_credential"
  | "coordinate_out_of_range";

type ResolvedOutput = Omit<
  AuthenticatedPriorLedgerOutput,
  "membershipProof" | "membershipProofCborHex"
>;
export type SpendInputSignerMissingEvidence =
  SignerResult<AuthenticatedPriorLedgerOutput>;
export type SignerResult<R extends ResolvedOutput = ResolvedOutput> =
  SpendInputSignerMissingFinding &
    SignerWitnessScanEvidence &
    Readonly<{
      canonicalTransactionCborHex: string;
      inputFieldPreimageHex: string;
      /** The ledger root before the subject's own event, which the thread's
       * pre-state step opens from the challenged header's transition trace. */
      priorRoot: string;
      route: SpendInputSignerMissingRoute;
      /** Absent only for an out-of-range coordinate. */
      resolved?: R;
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

const signerMaterial = (subject: VerdictSubject, bytes: Uint8Array) =>
  subject.source_kind === 1n
    ? deriveMidgardForcedTxFaultEvidenceMaterial(bytes)
    : nativeScanFields(bytes);

const signerWitnesses = (
  subject: VerdictSubject,
  material: ReturnType<typeof signerMaterial>,
) => {
  if (material.transactionId.toString("hex") !== subject.transaction_id)
    return fail("transaction identity was substituted");
  const witnessPreimage = material.fieldPreimages[7]!;
  const witnesses = decodeMidgardAddressWitnessFieldPreimage(witnessPreimage);
  // The aggregate field bound applies on every route.
  if (witnesses.length > SPEND_INPUT_SIGNER_MAX_WITNESSES)
    return fail("address-witness frontier exceeds the canonical maximum");
  return witnesses;
};

const spendSigner = (
  output: Buffer,
  transactionId: string,
  witnesses: ReturnType<typeof signerWitnesses>,
) => {
  const { paymentCredential } = decodeMidgardAddressBytes(
    decodeMidgardTxOutput(output).address,
  );
  if (paymentCredential.kind !== "PubKey") return undefined;
  const paymentCredentialHex = paymentCredential.hash.toString("hex");
  return {
    paymentCredentialHex,
    ...scanSignerWitnesses({ transactionId, witnesses, paymentCredentialHex }),
  };
};

const prepareEvidence = <R extends ResolvedOutput>({
  subject,
  inputIndex,
  canonicalTransactionCbor,
  resolved,
  priorRoot = resolved?.priorRoot,
}: SpendInputSignerMissingFinding & {
  readonly canonicalTransactionCbor: Uint8Array;
  /** Required for an in-range coordinate; absent for any other. */
  readonly resolved?: R;
  /** Defaults to `resolved.priorRoot`; required when `resolved` is absent. */
  readonly priorRoot?: string;
}): SignerResult<R> => {
  classifySpendInputSignerMissingFinding({ subject, inputIndex });
  if (priorRoot === undefined) return fail("prior-ledger root is required");
  if (resolved !== undefined && resolved.priorRoot !== priorRoot)
    return fail("resolved prior-ledger output names another root");
  const material = signerMaterial(subject, canonicalTransactionCbor);
  const witnesses = signerWitnesses(subject, material);
  const witnessPreimage = material.fieldPreimages[7]!;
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
  ): SignerResult<R> => {
    // No signer is required, so no scan runs: the verdict step 02 writes is
    // `signer_required = False, signer_present = False` by construction.
    if (subject.direction !== PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION)
      return fail(
        route === "script_credential"
          ? "selected spend input is not key locked"
          : "input coordinate is out of range",
      );
    return Object.freeze({
      ...common,
      route,
      signerRequired: false,
      ...(resolved === undefined ? {} : { resolved }),
      signerPresent: false,
      checkpoints: Object.freeze([]),
    });
  };
  const selected = claimedItem(
    decodeMidgardInputFieldPreimage(material.fieldPreimages[0]!),
    inputIndex,
  );
  if (selected === undefined) {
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
  const scan = spendSigner(outputCbor, subject.transaction_id, witnesses);
  if (scan === undefined) {
    return direct("script_credential");
  }
  const evidence: SignerResult<R> = Object.freeze({
    ...common,
    route: "witness_scan",
    signerRequired: true,
    resolved,
    ...scan,
  });
  if (!signerWitnessVerdictCloses(evidence))
    return fail("authenticated signer state agrees with the operator verdict");
  return evidence;
};

export const prepareSpendInputSignerMissingEvidence =
  prepareEvidence<AuthenticatedPriorLedgerOutput>;

/** One transaction event of the block with the spend coordinates the replay
 * inspects in it: every input of an accepted transaction, or the input a
 * forced rejection for this reason cites. */
export type SpendInputSignerReplayEvent = Readonly<{
  subject: VerdictSubject;
  eventKey: EventKey;
  transactionCbor: Uint8Array;
  claimedInput?: bigint;
}>;

/** Only classification supplies verified normal transaction IDs. Proof
 * preparation always opens the complete frontier, including forced claims. */
export const spendInputSignerReplayEvents = (
  block: CanonicalBlockEvidence,
  verified?: (txId: string) => boolean,
): readonly SpendInputSignerReplayEvent[] => {
  const events: SpendInputSignerReplayEvent[] = [];
  block.reconstruction.transactions.forEach(({ txId, fullTransactionCbor }) => {
    if (verified?.(txId)) return;
    events.push({
      subject: acceptedVerdictSubject(txId),
      eventKey: { L2TransactionEventKey: { tx_id: txId } },
      transactionCbor: fullTransactionCbor,
    });
  });
  block.reconstruction.forcedTransactions.forEach((transaction) => {
    const { verdict } = transaction.value;
    const reason =
      verdict === "ForcedTxValid" ? null : verdict.ForcedTxInvalid.reason;
    if (
      reason !== null &&
      (typeof reason === "string" || !("SpendInputSignerMissing" in reason))
    )
      return;
    events.push({
      subject: forcedVerdictSubject({
        transactionId: transaction.value.tx_id,
        sourceKey: transaction.key,
        rejectionReason: reason,
      }),
      eventKey: { ForcedTransactionEventKey: { tx_order_id: transaction.key } },
      transactionCbor: transaction.fullTransactionCbor,
      ...(reason === null
        ? {}
        : { claimedInput: reason.SpendInputSignerMissing.input_index }),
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

type EventInput = {
  readonly block: CanonicalBlockEvidence;
  readonly predecessor: Ledger | undefined;
  readonly event: SpendInputSignerReplayEvent;
  readonly detectionId?: string;
};
/** Resolve each spend against its own step's pre-state. An absent input
 * belongs to the input-existence family. An earlier step that cannot be
 * applied remains a replay prerequisite. */
const inspectEvent = async <T>(
  { block, predecessor, event, detectionId }: EventInput,
  select: (finding: SignerResult, entry: LedgerRead | undefined) => Promise<T>,
): Promise<readonly T[]> => {
  const step = eventStep(block, event.eventKey);
  const material = signerMaterial(event.subject, event.transactionCbor);
  const items = decodeMidgardFieldPreimage(material.fieldPreimages[0]!);
  const witnesses = signerWitnesses(event.subject, material);
  const { claimedInput } = event;
  const selectedItem =
    claimedInput === undefined ? undefined : claimedItem(items, claimedInput);
  const keys =
    claimedInput === undefined
      ? items
      : selectedItem === undefined
        ? []
        : [selectedItem];
  const read =
    keys.length === 0
      ? undefined
      : await readingLedger(SPEND_INPUT_SIGNER_MISSING_CATEGORY, async () => {
          const ledger = await ledgerBeforeTraceStep(
            block.reconstruction,
            step.step_index,
            predecessor,
          );
          return ledger.read(keys);
        });
  const detections: T[] = [];
  const count = claimedInput === undefined ? items.length : 1;
  for (let i = 0; i < count; i++) {
    const inputIndex = claimedInput ?? BigInt(i);
    const selected = keys[i];
    const entry =
      selected === undefined ? undefined : read?.get(selected.toString("hex"));
    let resolved: ResolvedOutput | undefined;
    if (selected !== undefined) {
      if (entry?.output === undefined) continue;
      const { output } = entry;
      const scan = spendSigner(output, event.subject.transaction_id, witnesses);
      if (
        !signerWitnessVerdictCloses({
          subject: event.subject,
          signerRequired: scan !== undefined,
          signerPresent: scan?.signerPresent ?? false,
        })
      )
        continue;
      const { leaf: descriptor } = ledgerEntryLeaf(
        { outRef: selected, output },
        SPEND_INPUT_SIGNER_MISSING_CATEGORY,
      );
      const { txId, outputIndex } = decodeMidgardSpendInputItem(selected);
      resolved = {
        priorRoot: step.pre_utxos_root,
        transactionId: Buffer.from(txId).toString("hex"),
        outputIndex,
        descriptorCborHex: descriptor.toString("hex"),
        outputCborHex: output.toString("hex"),
      };
    }
    const finding = prepareEvidence({
      subject: event.subject,
      inputIndex,
      canonicalTransactionCbor: event.transactionCbor,
      ...(resolved === undefined ? {} : { resolved }),
      priorRoot: step.pre_utxos_root,
    });
    if (
      detectionId === undefined ||
      spendInputSignerDetectionId(finding) === detectionId
    )
      detections.push(await select(finding, entry));
  }
  return detections;
};

/** The workflow identity binds the descriptor, independently of its MPF path. */
export const spendInputSignerFindings = (input: EventInput) =>
  inspectEvent(input, async (finding) => finding);

export const detectSpendInputSignerMissingEvent = (
  input: EventInput,
): Promise<readonly SpendInputSignerMissingEvidence[]> =>
  inspectEvent(input, async ({ resolved, ...finding }, entry) => {
    if (resolved === undefined) return Object.freeze(finding);
    const proof = await readingLedger(
      SPEND_INPUT_SIGNER_MISSING_CATEGORY,
      entry!.proof,
    );
    const membershipProofCborHex = proof.toString("hex");
    return Object.freeze({
      ...finding,
      resolved: {
        ...resolved,
        membershipProofCborHex,
        membershipProof: Data.from(membershipProofCborHex, Proof),
      },
    });
  });

/** Open only the selected proof, or all proofs for an untargeted replay. */
export const detectSpendInputSignerMissingCompleteReplay = async (
  input: Omit<EventInput, "event">,
): Promise<readonly SpendInputSignerMissingEvidence[]> => {
  const detections: SpendInputSignerMissingEvidence[] = [];
  for (const event of spendInputSignerReplayEvents(input.block))
    detections.push(
      ...(await detectSpendInputSignerMissingEvent({ ...input, event })),
    );
  return Object.freeze(detections);
};

/** A decision must identify exactly one finding in the authenticated replay. */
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
