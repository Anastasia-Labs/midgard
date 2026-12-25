import {
  decodeMidgardFieldPreimage,
  decodeMidgardSpendInputItem,
} from "@al-ft/midgard-core";
import { MidgardTxCodecError } from "@al-ft/midgard-core/codec/errors";
import { EMPTY_MERKLE_TREE_ROOT } from "@al-ft/midgard-sdk/core";

import { ledgerBeforeStep, readingLedger } from "../event-ledger.ledger.js";
import {
  EventLedgerOutputNotCanonical,
  EventLedgerReplayRefusal,
} from "../event-ledger.steps.js";
import { type CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import { readInputSource } from "../input-existence/source.js";
import { type LedgerAt, predecessorLedger } from "../ledger-at.js";
import type { Ledger } from "../ledger-store/index.js";
import { detectNetworkIdAcceptedForced } from "../network-id/accepted-forced.js";
import { findNetworkIdFaults } from "../network-id/evidence.js";
import { detectNetworkIdWrongfulRejections } from "../network-id/wrongful-rejection.js";
import { decodeTransactionMaterial } from "../prepare-double-spend.resolve-double-spend-pair.js";
import { ledgerKeyBytesHex } from "../step-support.js";
import { transactionVerified } from "../transaction-diagnosis.js";
import type { CanonicalViolationDetection } from "./classification.classify-canonical-block-violations.js";
import {
  DOUBLE_SPEND_VIOLATION_ID,
  NETWORK_ID_VIOLATION_ID,
} from "./classification.fraud-proof-classification-rules.js";
import {
  COMPLETE_CANONICAL_REPLAY_PREDECESSOR,
  type CompleteCanonicalReplayContext,
  type CompleteCanonicalReplayDecision,
  type CompleteCanonicalReplayPredecessor,
  predecessorLedgerByAuthority,
  requireReplayPredecessorLedger,
} from "./complete-replay.replay-context-identity.js";
import {
  acceptedTransactionSubject,
  sourceEventSubject,
  subjectOf,
} from "./detection-subject.js";

/**
 * Admits the ledger the challenged block starts from: `ledgerAt` is asked for
 * the ledger after the challenged header's `prev_header_hash`, and the answer
 * is refused unless it opens the header's `prev_utxos_root`. The returned
 * authority is non-revivable: only this module maps it to its ledger.
 */
export const admitCompleteCanonicalReplayPredecessor = async ({
  ledgerAt,
  currentEvidence,
}: {
  readonly ledgerAt: LedgerAt;
  readonly currentEvidence: CanonicalBlockEvidence;
}): Promise<CompleteCanonicalReplayPredecessor> => {
  const ledger = await predecessorLedger({
    prevHeaderHash: currentEvidence.header.prevHeaderHash,
    prevUtxosRoot: currentEvidence.header.prevUtxosRoot,
    ledgerAt,
    label: "complete replay predecessor ledger",
  });
  const authority: CompleteCanonicalReplayPredecessor = Object.freeze({
    schemaVersion: COMPLETE_CANONICAL_REPLAY_PREDECESSOR,
    challengedHeaderHash: currentEvidence.headerHash,
    headerHash: currentEvidence.header.prevHeaderHash,
    utxosRoot: ledger.root,
  });
  predecessorLedgerByAuthority.set(authority, ledger);
  return authority;
};

/**
 * The ledger the challenged block starts from, or `undefined` when the context
 * admitted no predecessor (then only the empty genesis ledger is available,
 * see `requireLedgerOpening`). Production family preparers use this instead of
 * accepting a caller-supplied ledger. Every family replaying the block reads
 * the one admitted `Ledger`, so they share the block's one walk.
 */
export const completeCanonicalReplayPredecessorStoreLedger = ({
  evidence,
  context,
}: {
  readonly evidence: CanonicalBlockEvidence;
  readonly context: CompleteCanonicalReplayContext | undefined;
}): Ledger | undefined => requireReplayPredecessorLedger({ evidence, context });

type CanonicalReplayJson =
  | null
  | string
  | readonly CanonicalReplayJson[]
  | { readonly [key: string]: CanonicalReplayJson };

export const canonicalizeReplayJson = (
  value: CanonicalReplayJson,
): CanonicalReplayJson => {
  if (Array.isArray(value)) return value.map(canonicalizeReplayJson);
  if (typeof value !== "object" || value === null) return value;
  return Object.freeze(
    Object.fromEntries(
      Object.entries(value)
        .sort(([left], [right]) => (left < right ? -1 : left > right ? 1 : 0))
        .map(([key, child]) => [key, canonicalizeReplayJson(child)]),
    ),
  );
};

export const replayDecisionJson = (
  replay: CompleteCanonicalReplayDecision,
): CanonicalReplayJson => ({
  replayVersion: replay.replayVersion,
  launchScope: replay.launchScope,
  headerHash: replay.headerHash,
  payloadEnvelopeSha256: replay.payloadEnvelopeSha256,
  payloadSha256: replay.payloadSha256,
  context: replay.context,
  detections: replay.detections.map((detection) => ({
    detectionId: detection.detectionId,
    headerHash: detection.headerHash,
    violationId: detection.violationId,
    position: detection.position.toString(),
    diagnostic: detection.diagnostic ?? null,
  })),
});

const outputReferenceKey = (input: {
  readonly transactionId: string;
  readonly outputIndex: bigint;
}): string => `${input.transactionId}#${input.outputIndex.toString()}`;

export const detectDoubleSpends = async (
  evidence: CanonicalBlockEvidence,
): Promise<readonly CanonicalViolationDetection[]> => {
  const transactions = await Promise.all(
    evidence.transactions.map(decodeTransactionMaterial),
  );
  const firstSpendByInput = new Map<
    string,
    { readonly transactionIndex: number; readonly transactionId: string }
  >();
  const detections: CanonicalViolationDetection[] = [];
  for (const [transactionIndex, transaction] of transactions.entries()) {
    const seenInTransaction = new Set<string>();
    for (const [inputIndex, input] of transaction.inputs.entries()) {
      const inputKey = outputReferenceKey(input);
      if (seenInTransaction.has(inputKey)) continue;
      seenInTransaction.add(inputKey);
      const first = firstSpendByInput.get(inputKey);
      if (first === undefined) {
        firstSpendByInput.set(inputKey, {
          transactionIndex,
          transactionId: transaction.nodeTxId,
        });
        continue;
      }
      if (first.transactionId === transaction.nodeTxId) continue;
      detections.push({
        ...acceptedTransactionSubject(
          first.transactionId,
          transaction.nodeTxId,
        ),
        detectionId: [
          DOUBLE_SPEND_VIOLATION_ID,
          first.transactionIndex.toString(),
          transactionIndex.toString(),
          inputIndex.toString(),
          inputKey,
        ].join(":"),
        headerHash: evidence.headerHash,
        violationId: DOUBLE_SPEND_VIOLATION_ID,
        position: BigInt(transactionIndex),
        diagnostic: `transactions ${first.transactionId} and ${transaction.nodeTxId} spend ${inputKey}`,
      });
    }
  }
  return detections;
};

export const PREDECESSOR_CONTEXT_UNAVAILABLE_VIOLATION_ID =
  "authenticated-predecessor-context-unavailable" as const;

export const EVENT_PRE_STATE_UNAVAILABLE_VIOLATION_ID =
  "authenticated-event-pre-state-unavailable" as const;

/** Scan the selected transaction's authenticated event ledger, including
 * earlier forced effects and withdrawals. A later creator never backfills it.
 * The block's one walk serves every event, so the events are scanned in step
 * order; their findings, and the first error, keep the block's source order. */
export const detectLedgerRelativeMissingInputs = async ({
  evidence,
  context,
  kind,
}: {
  readonly evidence: CanonicalBlockEvidence;
  readonly context: CompleteCanonicalReplayContext | undefined;
  readonly kind: "spend" | "reference";
}): Promise<readonly CanonicalViolationDetection[]> => {
  const predecessor = completeCanonicalReplayPredecessorStoreLedger({
    evidence,
    context,
  });
  const field = kind === "spend" ? 0 : 1;
  const violationId = field === 0 ? "non-existent-input" : "no-reference-input";
  const steps = evidence.reconstruction.eventToStepByFingerprint;
  const positions = { ForcedTransaction: 0, L2Transaction: 0 };
  const events = evidence.reconstruction.sourceEvents.flatMap((event) =>
    event.phase === "ForcedTransaction" || event.phase === "L2Transaction"
      ? [{ event, position: positions[event.phase]++ }]
      : [],
  );
  const scan = async ({
    event,
    position,
  }: (typeof events)[number]): Promise<
    readonly CanonicalViolationDetection[]
  > => {
    if (
      event.phase === "L2Transaction" &&
      transactionVerified(evidence.reconstruction, event.entry.txId)
    )
      return [];
    if (
      event.phase === "ForcedTransaction"
        ? event.entry.value.verdict !== "ForcedTxValid"
        : event.entry.validity !== "TxIsValid"
    )
      return [];
    let source: ReturnType<typeof readInputSource>;
    let items: readonly Buffer[];
    try {
      source = readInputSource({
        block: evidence,
        eventKey: event.eventKey,
      });
      items = decodeMidgardFieldPreimage(
        source.material.fieldPreimages[field]!,
      );
    } catch (error) {
      if (error instanceof MidgardTxCodecError) return [];
      throw error;
    }
    if (items.length === 0) return [];
    const subject = sourceEventSubject(event);
    const gap = (id: string, diagnostic: string) => [
      {
        ...subject,
        detectionId: `${id}:${kind}:${position}:${source.subject.transaction_id}`,
        headerHash: evidence.headerHash,
        violationId: id,
        position: BigInt(position),
        diagnostic,
      },
    ];
    if (
      predecessor === undefined &&
      evidence.header.prevUtxosRoot !== EMPTY_MERKLE_TREE_ROOT
    )
      return gap(
        PREDECESSOR_CONTEXT_UNAVAILABLE_VIOLATION_ID,
        "input classification requires the authenticated predecessor ledger",
      );
    const eventOpening = steps.get(event.fingerprint);
    if (eventOpening === undefined || eventOpening.value.phase !== event.phase)
      return gap(
        EVENT_PRE_STATE_UNAVAILABLE_VIOLATION_ID,
        "input classification requires the exact committed event-to-step opening",
      );
    let ledger: Ledger;
    try {
      ledger = await ledgerBeforeStep({
        block: evidence,
        eventKey: event.eventKey,
        stepIndex: eventOpening.value.step_index,
        predecessor,
      });
    } catch (cause) {
      if (cause instanceof EventLedgerReplayRefusal) {
        return gap(
          EVENT_PRE_STATE_UNAVAILABLE_VIOLATION_ID,
          `input classification event-pre-state hold: ${cause.reason}`,
        );
      }
      if (cause instanceof EventLedgerOutputNotCanonical) {
        return gap(
          EVENT_PRE_STATE_UNAVAILABLE_VIOLATION_ID,
          `input classification event-pre-state hold: output_not_canonical at step ${cause.step.toString()}`,
        );
      }
      throw cause;
    }
    let inputKeys: readonly string[];
    try {
      inputKeys = items.map((item) => {
        const decoded = decodeMidgardSpendInputItem(item);
        return ledgerKeyBytesHex({
          tx_id: Buffer.from(decoded.txId).toString("hex"),
          output_index: BigInt(decoded.outputIndex),
        });
      });
    } catch (error) {
      if (error instanceof MidgardTxCodecError) return [];
      throw error;
    }
    const held = await readingLedger(
      "input classification event pre-state",
      async () =>
        await ledger.read(inputKeys.map((key) => Buffer.from(key, "hex"))),
    );
    return inputKeys.flatMap((inputKey, inputIndex) => {
      if (held.get(inputKey)?.output !== undefined) return [];
      return [
        {
          ...subject,
          detectionId: `${violationId}:${position}:${inputIndex}:${source.subject.transaction_id}:${inputKey}`,
          headerHash: evidence.headerHash,
          violationId,
          position: BigInt(position),
          diagnostic: `accepted transaction ${source.subject.transaction_id} ${kind} input ${inputIndex} is absent at its authenticated event pre-state`,
        },
      ];
    });
  };
  const stepOf = ({ event }: (typeof events)[number]): bigint =>
    steps.get(event.fingerprint)?.value.step_index ?? -1n;
  const scanned = new Map<
    (typeof events)[number],
    | { readonly detections: readonly CanonicalViolationDetection[] }
    | { readonly error: unknown }
  >();
  for (const scanning of [...events].sort((left, right) => {
    const [a, b] = [stepOf(left), stepOf(right)];
    return a < b ? -1 : a > b ? 1 : 0;
  }))
    scanned.set(
      scanning,
      await scan(scanning).then(
        (detections) => ({ detections }),
        (error: unknown) => ({ error }),
      ),
    );
  return events.flatMap((event) => {
    const outcome = scanned.get(event)!;
    if ("error" in outcome) throw outcome.error;
    return outcome.detections;
  });
};

export const detectNetworkIds = (
  evidence: CanonicalBlockEvidence,
): readonly CanonicalViolationDetection[] => [
  ...detectAcceptedNetworkIds(evidence),
  ...(evidence.header.expectedNetworkId === 0n ||
  evidence.header.expectedNetworkId === 1n
    ? detectNetworkIdAcceptedForced({
        block: evidence,
        expectedNetworkId: evidence.header.expectedNetworkId,
      }).map((detection) => ({
        ...subjectOf(detection),
        detectionId: detection.detectionId,
        headerHash: detection.headerHash,
        violationId: detection.violationId,
        position: detection.position,
        diagnostic: `accepted forced transaction ${detection.transactionId} carries a foreign network at its ${detection.faultClaim.kind} claim`,
      }))
    : []),
  ...detectNetworkIdWrongfulRejectionsForHeader(evidence).map((detection) => ({
    ...subjectOf(detection),
    detectionId: detection.detectionId,
    headerHash: detection.headerHash,
    violationId: detection.violationId,
    position: detection.position,
    diagnostic: `forced transaction ${detection.transactionId} was rejected for NetworkIdMismatch despite every authenticated network id agreeing with the committed expectation`,
  })),
];

/**
 * The forced direction argues about a rejection typed `NetworkIdMismatch`, and
 * that argument only exists against a committed expectation the ledger can
 * actually carry. A header expecting anything but mainnet/testnet is a
 * different fault, so it contributes no wrongful-rejection detection here.
 */
const detectNetworkIdWrongfulRejectionsForHeader = (
  evidence: CanonicalBlockEvidence,
) => {
  const expectedNetworkId = evidence.header.expectedNetworkId;
  return expectedNetworkId === 0n || expectedNetworkId === 1n
    ? detectNetworkIdWrongfulRejections({
        block: evidence,
        expectedNetworkId,
      })
    : [];
};

const detectAcceptedNetworkIds = (
  evidence: CanonicalBlockEvidence,
): readonly CanonicalViolationDetection[] =>
  evidence.transactions.flatMap((transaction, transactionIndex) => {
    let faults: ReturnType<typeof findNetworkIdFaults>;
    try {
      faults = findNetworkIdFaults({
        evidence: {
          source: "retained-da",
          evidenceSourceId: evidence.provenance.da.sourceId,
          nativeTxCanonicalCbor: transaction.txCbor,
        },
        expectedNetworkId: evidence.header.expectedNetworkId,
      });
    } catch (error) {
      if (error instanceof MidgardTxCodecError) return [];
      throw error;
    }
    return faults.map((fault) => ({
      ...acceptedTransactionSubject(transaction.nodeTxId),
      detectionId:
        fault.kind === "transaction-network"
          ? `${NETWORK_ID_VIOLATION_ID}:${transactionIndex.toString()}:transaction`
          : `${NETWORK_ID_VIOLATION_ID}:${transactionIndex.toString()}:output:${fault.outputIndex.toString()}`,
      headerHash: evidence.headerHash,
      violationId: NETWORK_ID_VIOLATION_ID,
      position: BigInt(transactionIndex),
      diagnostic:
        fault.kind === "transaction-network"
          ? `transaction ${transaction.nodeTxId} carries the wrong explicit network id`
          : `transaction ${transaction.nodeTxId} output ${fault.outputIndex.toString()} carries the wrong network id`,
    }));
  });
