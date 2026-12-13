import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import {
  admitAuthenticatedStateQueueHeaderObservation,
  admitEvidenceProvenance,
  assertSecurityGradeEvidence,
  type AuthenticatedStateQueueHeaderObservation,
  CanonicalEvidenceRejection,
} from "@al-ft/midgard-sdk/fraud-proof";

import {
  fieldPreimageLengthEvidenceFromVerifiedPayload,
  type RoutedFieldPreimageLengthEvidence,
} from "../field-preimage-length-mismatch/evidence.js";
import type { LedgerScratch } from "../ledger-store/scratch.js";
import {
  detectMintDeclaredAssetLimitAcceptedRawReplay,
  mintDeclaredAssetLimitFromAcceptedTransactions,
  type MintDeclaredAssetLimitRawBlockEvidence,
  type MintDeclaredAssetLimitReplayDetection,
} from "../mint-declared-asset-limit/replay.js";
import { observersForbiddenFromAcceptedTransactions } from "../observers-forbidden-on-untagged-network/raw-evidence.js";
import {
  detectObserversForbiddenAcceptedRawReplay,
  type ObserversForbiddenRawBlockEvidence,
  type ObserversForbiddenReplayDetection,
} from "../observers-forbidden-on-untagged-network/replay.js";
import { fetchClassificationPayload } from "../retained-payload-replay-source.js";
import { TransitionTraceChallengerError } from "../transition-trace/errors.js";
import type { RetainedDaPayloadSource } from "../transition-trace/fetch.admit-retained-da-provenance.js";
import { TransactionOpening } from "../transition-trace/transaction-opening.js";
import { acceptedTransactionEvidence } from "./accepted-transactions.js";
import {
  type CanonicalBlockEvidence,
  canonicalBlockEvidenceFromOwnedPayload,
} from "./canonical-block-evidence.js";
import {
  type CanonicalDecodabilityRawBlockEvidence,
  canonicalDecodabilityRawBlockEvidenceFromVerifiedPayload,
} from "./canonical-decodability-raw-evidence.js";
import {
  type L2TxMistagRawBlockEvidence,
  rawNormalLeavesFromVerifiedPayload,
} from "./l2-tx-mistag-raw-evidence.js";

const FRAUD_PROOF_EVIDENCE_ROUTE =
  "midgard-production-fraud-proof-evidence-route-v1" as const;

export type FraudProofEvidence =
  | Readonly<{
      schemaVersion: typeof FRAUD_PROOF_EVIDENCE_ROUTE;
      kind: "canonical_block";
      evidence: CanonicalBlockEvidence;
    }>
  | Readonly<{
      schemaVersion: typeof FRAUD_PROOF_EVIDENCE_ROUTE;
      kind: "canonical_decodability";
      evidence: CanonicalDecodabilityRawBlockEvidence;
    }>
  | Readonly<{
      schemaVersion: typeof FRAUD_PROOF_EVIDENCE_ROUTE;
      kind: "field_preimage_length_mismatch";
      evidence: RoutedFieldPreimageLengthEvidence;
    }>
  | Readonly<{
      schemaVersion: typeof FRAUD_PROOF_EVIDENCE_ROUTE;
      kind: "l2_tx_mistag";
      evidence: L2TxMistagRawBlockEvidence;
    }>
  | Readonly<{
      schemaVersion: typeof FRAUD_PROOF_EVIDENCE_ROUTE;
      kind: "mint_declared_asset_limit";
      evidence: MintDeclaredAssetLimitRawBlockEvidence;
      selected: MintDeclaredAssetLimitReplayDetection;
    }>
  | Readonly<{
      schemaVersion: typeof FRAUD_PROOF_EVIDENCE_ROUTE;
      kind: "observers_forbidden_on_untagged_network";
      evidence: ObserversForbiddenRawBlockEvidence;
      selected: ObserversForbiddenReplayDetection;
    }>;

const isAuthenticatedCommittedFieldDefect = (
  cause: unknown,
): cause is TransitionTraceChallengerError =>
  cause instanceof TransitionTraceChallengerError &&
  cause.code === "authenticatedCommittedFieldDefect";

const isAuthenticatedFieldPreimageLengthDefect = (
  cause: unknown,
): cause is TransitionTraceChallengerError =>
  cause instanceof TransitionTraceChallengerError &&
  cause.code === "malformedPayload" &&
  cause.message.startsWith("Failed to authenticate forced_transactions[");

type FetchOptions = {
  readonly observation: AuthenticatedStateQueueHeaderObservation;
  readonly scratch?: LedgerScratch | undefined;
  readonly sources: readonly RetainedDaPayloadSource[];
  readonly retries?: number;
  readonly minimumConfirmationDepth?: number;
};

export type TakeTransactionFields = TransactionOpening["take"];

/** The classifier alone receives transaction fields from this fetch. */
export const fetchClassificationEvidence = async (
  options: FetchOptions,
): Promise<{
  readonly routed: FraudProofEvidence;
  readonly takeTransactionFields: TakeTransactionFields;
}> => {
  const opening = new TransactionOpening();
  const routed = await fetchEvidence(options, opening);
  return { routed, takeTransactionFields: opening.take };
};

export const fetchFraudProofEvidence = (options: FetchOptions) =>
  fetchEvidence(options);

/**
 * Committed-field envelope faults and forced field-length mismatches.
 *
 * One public retained-DA payload is fetched and admitted once. The raw
 * mint and observer checks precede strict field decoding. Only dedicated
 * reconstruction failures after root authentication against L1 may admit
 * a committed-field or field-length route. A committed-field or
 * field-length route may instead yield `l2_tx_mistag`, for a normal leaf
 * committed with a non-zero validity code that precedes the defect. Transport,
 * provenance, finality, envelope, header, root, and count errors propagate
 * unchanged.
 */
const fetchEvidence = async (
  {
    scratch,
    observation,
    sources,
    retries,
    minimumConfirmationDepth,
  }: FetchOptions,
  opening?: TransactionOpening,
): Promise<FraudProofEvidence> => {
  if (sources.length === 0) {
    throw new CanonicalEvidenceRejection(
      "da_evidence_wrong_trust_class",
      "no public DA source was configured",
    );
  }
  const admittedObservation =
    await admitAuthenticatedStateQueueHeaderObservation({
      observation,
      ...(minimumConfirmationDepth === undefined
        ? {}
        : { minimumConfirmationDepth }),
    });
  const fetched = await fetchClassificationPayload(
    {
      headerHash: admittedObservation.headerHash,
      sources,
      ...(retries === undefined ? {} : { retries }),
    },
    opening?.material.set.bind(opening.material),
  );
  const daProvenance = assertSecurityGradeEvidence(
    admitEvidenceProvenance({ provenance: fetched.provenance }),
  );
  let acceptedMintFailure: unknown;
  let acceptedObserversFailure: unknown;
  // Raw defects have priority over strict decoding of the same fields.
  const earlyRoute = async (): Promise<FraudProofEvidence | undefined> => {
    const raw = await acceptedTransactionEvidence(
      {
        observation: admittedObservation,
        payloadEnvelopeCbor: fetched.payloadEnvelopeCbor,
        daProvenance,
        ...(minimumConfirmationDepth === undefined
          ? {}
          : { minimumConfirmationDepth }),
      },
      scratch,
      opening,
    ).catch((cause: unknown) => {
      acceptedMintFailure = cause;
      return undefined;
    });
    if (raw === undefined) return undefined;
    try {
      const evidence = mintDeclaredAssetLimitFromAcceptedTransactions(raw);
      // Both scans walk the authenticated leaf order and emit at most one
      // finding per leaf, so their first finding has the lowest position.
      const selected =
        detectMintDeclaredAssetLimitAcceptedRawReplay(evidence)[0];
      if (selected !== undefined)
        return Object.freeze({
          schemaVersion: FRAUD_PROOF_EVIDENCE_ROUTE,
          kind: "mint_declared_asset_limit",
          evidence,
          selected,
        });
    } catch (cause) {
      acceptedMintFailure = cause;
    }
    try {
      const evidence = observersForbiddenFromAcceptedTransactions(raw);
      const selected = detectObserversForbiddenAcceptedRawReplay(evidence)[0];
      if (selected !== undefined)
        return Object.freeze({
          schemaVersion: FRAUD_PROOF_EVIDENCE_ROUTE,
          kind: "observers_forbidden_on_untagged_network",
          evidence,
          selected,
        });
    } catch (cause) {
      acceptedObserversFailure = cause;
    }
    return undefined;
  };
  const early = await earlyRoute();
  if (early !== undefined) return early;
  let defectRoute: "canonical_decodability" | "field_preimage_length_mismatch";
  try {
    const evidence = await canonicalBlockEvidenceFromOwnedPayload(
      {
        scratch,
        observation: admittedObservation,
        payloadEnvelopeCbor: fetched.payloadEnvelopeCbor,
        daProvenance,
        ...(minimumConfirmationDepth === undefined
          ? {}
          : { minimumConfirmationDepth }),
      },
      opening,
    );
    if (acceptedMintFailure !== undefined) {
      throw new Error(
        `Accepted mint replay failed: ${formatUnknownError(acceptedMintFailure)}`,
      );
    }
    if (acceptedObserversFailure !== undefined) {
      throw new Error(
        `Accepted observer replay failed: ${formatUnknownError(acceptedObserversFailure)}`,
      );
    }
    return Object.freeze({
      schemaVersion: FRAUD_PROOF_EVIDENCE_ROUTE,
      kind: "canonical_block",
      evidence,
    });
  } catch (cause) {
    if (isAuthenticatedCommittedFieldDefect(cause)) {
      defectRoute = "canonical_decodability";
    } else if (isAuthenticatedFieldPreimageLengthDefect(cause)) {
      defectRoute = "field_preimage_length_mismatch";
    } else {
      throw cause;
    }
  }

  if (defectRoute === "field_preimage_length_mismatch") {
    // Only forced entries carry a claimed field-length vector.
    return Object.freeze({
      schemaVersion: FRAUD_PROOF_EVIDENCE_ROUTE,
      kind: "field_preimage_length_mismatch",
      evidence: await fieldPreimageLengthEvidenceFromVerifiedPayload({
        observation: admittedObservation,
        payloadEnvelopeCbor: fetched.payloadEnvelopeCbor,
      }),
    });
  }

  const leaves = await rawNormalLeavesFromVerifiedPayload({
    observation: admittedObservation,
    payloadEnvelopeCbor: fetched.payloadEnvelopeCbor,
    daProvenance,
    ...(minimumConfirmationDepth === undefined
      ? {}
      : { minimumConfirmationDepth }),
  });
  const mistag =
    leaves.mistag === undefined
      ? undefined
      : Object.freeze({
          schemaVersion: FRAUD_PROOF_EVIDENCE_ROUTE,
          kind: "l2_tx_mistag" as const,
          evidence: leaves.mistag.evidence,
        });
  const mistagOrder = leaves.mistag?.order;
  let evidence: CanonicalDecodabilityRawBlockEvidence;
  try {
    evidence = await canonicalDecodabilityRawBlockEvidenceFromVerifiedPayload({
      observation: admittedObservation,
      payloadEnvelopeCbor: fetched.payloadEnvelopeCbor,
      daProvenance,
      ...(minimumConfirmationDepth === undefined
        ? {}
        : { minimumConfirmationDepth }),
      orderOf: leaves.orderOf,
    });
  } catch (cause) {
    if (mistag === undefined) throw cause;
    return mistag;
  }
  // Canonical decodability precedes mistag in catalogue order.
  if (
    mistag !== undefined &&
    mistagOrder !== undefined &&
    leaves.orderOf(evidence.selected.transactionIndex) > mistagOrder
  )
    return mistag;
  return Object.freeze({
    schemaVersion: FRAUD_PROOF_EVIDENCE_ROUTE,
    kind: "canonical_decodability",
    evidence,
  });
};
