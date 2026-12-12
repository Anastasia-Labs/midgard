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
import {
  detectMintDeclaredAssetLimitAcceptedRawReplay,
  type MintDeclaredAssetLimitRawBlockEvidence,
  mintDeclaredAssetLimitRawBlockEvidenceFromVerifiedPayload,
  type MintDeclaredAssetLimitReplayDetection,
} from "../mint-declared-asset-limit/replay.js";
import {
  detectObserversForbiddenAcceptedRawReplay,
  type ObserversForbiddenRawBlockEvidence,
  observersForbiddenRawBlockEvidenceFromVerifiedPayload,
  type ObserversForbiddenReplayDetection,
} from "../observers-forbidden-on-untagged-network/replay.js";
import { TransitionTraceChallengerError } from "../transition-trace/errors.js";
import type { RetainedDaPayloadSource } from "../transition-trace/fetch.admit-retained-da-provenance.js";
import { fetchRetainedDaPayloadByHeaderHash } from "../transition-trace/fetch.retained-block.js";
import {
  type CanonicalBlockEvidence,
  canonicalBlockEvidenceFromVerifiedPayload,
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

/**
 * Committed-field envelope faults and forced field-length mismatches.
 *
 * One public retained-DA payload is fetched and admitted once. Canonical
 * reconstruction is always attempted first. Only its dedicated typed error,
 * emitted after the raw transactions root/count and header are authenticated
 * against L1, may enter a raw-fault preparation route. A committed-field or
 * field-length route may instead yield `l2_tx_mistag`, for a normal leaf
 * committed with a non-zero validity code that precedes the defect. Transport,
 * provenance, finality, envelope, header, root, and count errors propagate
 * unchanged.
 */
export const fetchFraudProofEvidence = async ({
  observation,
  sources,
  retries,
  minimumConfirmationDepth,
}: {
  readonly observation: AuthenticatedStateQueueHeaderObservation;
  readonly sources: readonly RetainedDaPayloadSource[];
  readonly retries?: number;
  readonly minimumConfirmationDepth?: number;
}): Promise<FraudProofEvidence> => {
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
  const fetched = await fetchRetainedDaPayloadByHeaderHash({
    headerHash: admittedObservation.headerHash,
    sources,
    ...(retries === undefined ? {} : { retries }),
  });
  const daProvenance = assertSecurityGradeEvidence(
    admitEvidenceProvenance({ provenance: fetched.provenance }),
  );
  const acceptedMintLimitRoute = async (): Promise<
    | Extract<
        FraudProofEvidence,
        { readonly kind: "mint_declared_asset_limit" }
      >
    | undefined
  > => {
    const evidence =
      await mintDeclaredAssetLimitRawBlockEvidenceFromVerifiedPayload({
        observation: admittedObservation,
        payloadEnvelopeCbor: fetched.payloadEnvelopeCbor,
        daProvenance,
      });
    const detections = detectMintDeclaredAssetLimitAcceptedRawReplay(evidence);
    if (detections.length === 0) return undefined;
    const selected = [...detections].sort((left, right) =>
      left.position < right.position
        ? -1
        : left.position > right.position
          ? 1
          : left.detectionId < right.detectionId
            ? -1
            : left.detectionId > right.detectionId
              ? 1
              : 0,
    )[0]!;
    return Object.freeze({
      schemaVersion: FRAUD_PROOF_EVIDENCE_ROUTE,
      kind: "mint_declared_asset_limit",
      evidence,
      selected,
    });
  };
  const acceptedObserversRoute = async (): Promise<
    | Extract<
        FraudProofEvidence,
        { readonly kind: "observers_forbidden_on_untagged_network" }
      >
    | undefined
  > => {
    const evidence =
      await observersForbiddenRawBlockEvidenceFromVerifiedPayload({
        observation: admittedObservation,
        payloadEnvelopeCbor: fetched.payloadEnvelopeCbor,
        daProvenance,
        ...(minimumConfirmationDepth === undefined
          ? {}
          : { minimumConfirmationDepth }),
      });
    const selected = [
      ...detectObserversForbiddenAcceptedRawReplay(evidence),
    ].sort((left, right) =>
      left.position < right.position
        ? -1
        : left.position > right.position
          ? 1
          : left.detectionId.localeCompare(right.detectionId),
    )[0];
    if (selected === undefined) return undefined;
    return Object.freeze({
      schemaVersion: FRAUD_PROOF_EVIDENCE_ROUTE,
      kind: "observers_forbidden_on_untagged_network",
      evidence,
      selected,
    });
  };
  let acceptedMintFailure: unknown;
  try {
    const acceptedMint = await acceptedMintLimitRoute();
    if (acceptedMint !== undefined) return acceptedMint;
  } catch (cause) {
    acceptedMintFailure = cause;
  }
  let acceptedObserversFailure: unknown;
  try {
    const acceptedObservers = await acceptedObserversRoute();
    if (acceptedObservers !== undefined) return acceptedObservers;
  } catch (cause) {
    acceptedObserversFailure = cause;
  }
  let defectRoute: "canonical_decodability" | "field_preimage_length_mismatch";
  try {
    const evidence = await canonicalBlockEvidenceFromVerifiedPayload({
      observation: admittedObservation,
      payloadEnvelopeCbor: fetched.payloadEnvelopeCbor,
      daProvenance,
      ...(minimumConfirmationDepth === undefined
        ? {}
        : { minimumConfirmationDepth }),
    });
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
