import {
  rootSummaryFromHeader,
  validationSummaryFromHeader,
} from "../da/libp2p/attestations.da-signature-record-from-attestation.js";
import { isVerifiedPayload } from "../da/libp2p/attestations.store-backed-da-attestation-protocol.js";
import type {
  DaPayloadRecord,
  DaSignatureRecord,
  StateQueueHeaderRecord,
} from "../domain.js";
import {
  type DaAvailabilityCommitmentAuthority,
  deriveExpectedDaAvailabilityCommitment,
} from "../peer/signatures.js";
import type { DaCommitteeValidation } from "../signer.js";
import type { CommitteeStore } from "../store.js";
import type {
  DaAttestationContext,
  ReconcileAttestationArgs,
} from "./on-chain.js";

export type SubmitterReconcileStatus = "reconciled" | "post_failed" | "skipped";

export type SubmitterReconcileResult = {
  readonly status: SubmitterReconcileStatus;
  readonly reason?: string;
};

export type SubmitterReconcilerDeps = {
  readonly deploymentFingerprint: string;
  readonly committeeValidation: DaCommitteeValidation;
  readonly availabilityCommitmentAuthority: DaAvailabilityCommitmentAuthority;
  readonly store: Pick<CommitteeStore, "getDaPayload" | "listDaSignatures">;
  readonly coordinator: {
    readonly reconcileAttestation: (
      args: ReconcileAttestationArgs,
    ) => Promise<"posted" | "post_failed">;
    readonly lastPublishError?: (
      record: Pick<DaSignatureRecord, "headerHash">,
    ) => string | undefined;
  };
  readonly peerPoller?: {
    readonly pollPeerSignatures: (headerHash: string) => Promise<void>;
  };
  readonly submitterId?: string;
};

export class SubmitterReconciler {
  private readonly deps: SubmitterReconcilerDeps;

  constructor(deps: SubmitterReconcilerDeps) {
    this.deps = deps;
  }

  async reconcileHeader(
    header: StateQueueHeaderRecord,
  ): Promise<SubmitterReconcileResult> {
    // Whether the header is owed at all is the caller's read of the tick's
    // facts (`reconcileStandingOf`); an attested output is out of scope.
    if (!isReconcilableHeader(header)) {
      return { status: "skipped", reason: "header is not in submitter scope" };
    }
    const payload = await this.deps.store.getDaPayload(header.headerHash);
    if (!isVerifiedPayload(payload)) {
      return { status: "skipped", reason: "verified payload is not available" };
    }
    await this.deps.peerPoller?.pollPeerSignatures(header.headerHash);
    const expectedCommitment = deriveExpectedDaAvailabilityCommitment({
      authority: this.deps.availabilityCommitmentAuthority,
      headerHash: header.headerHash,
      payloadCborHex: payload.payloadCborHex,
      payloadSha256: payload.payloadSha256,
    });
    const witnessHexes = await this.validWitnessHexes(
      header.headerHash,
      payload,
      expectedCommitment.commitmentCbor,
      expectedCommitment.commitmentDigest,
    );
    const context = contextFromHeader({
      deploymentFingerprint: this.deps.deploymentFingerprint,
      committeeSignersHash: this.deps.committeeValidation.committeeSignersHash,
      header,
      payload,
      availabilityCommitmentCbor: expectedCommitment.commitmentCbor,
      availabilityCommitmentDigest: expectedCommitment.commitmentDigest,
    });
    const result = await this.deps.coordinator.reconcileAttestation({
      context,
      witnessHexes,
      requireThresholdWitnesses: true,
      submitterId: this.deps.submitterId,
    });
    return result === "posted"
      ? { status: "reconciled" }
      : {
          status: "post_failed",
          reason:
            this.deps.coordinator.lastPublishError?.({
              headerHash: header.headerHash,
            }) ?? "L1 reconciliation failed",
        };
  }

  private async validWitnessHexes(
    headerHash: string,
    payload: DaPayloadRecord,
    expectedAvailabilityCommitmentCbor: string,
    expectedAvailabilityCommitmentDigest: string,
  ): Promise<readonly string[]> {
    const committeeSize = this.deps.committeeValidation.committeeKeys.length;
    const committeeSignersHash =
      this.deps.committeeValidation.committeeSignersHash;
    const selected = new Map<number, string>();
    for (const signature of await this.deps.store.listDaSignatures(
      headerHash,
    )) {
      if (
        signature.deploymentFingerprint !== this.deps.deploymentFingerprint ||
        signature.headerHash !== headerHash ||
        signature.payloadHash !== payload.payloadSha256 ||
        signature.committeeSignersHash !== committeeSignersHash ||
        signature.availabilityCommitmentCbor !==
          expectedAvailabilityCommitmentCbor ||
        signature.availabilityCommitmentDigest !==
          expectedAvailabilityCommitmentDigest ||
        signature.signerIndex < 0 ||
        signature.signerIndex >= committeeSize
      ) {
        continue;
      }
      if (!selected.has(signature.signerIndex)) {
        selected.set(signature.signerIndex, signature.signatureWitness);
      }
    }
    return [...selected.values()];
  }
}

const isReconcilableHeader = (header: StateQueueHeaderRecord): boolean =>
  header.finalized &&
  (header.status === "unattested" || header.status === "attesting");

const contextFromHeader = ({
  deploymentFingerprint,
  committeeSignersHash,
  header,
  payload,
  availabilityCommitmentCbor,
  availabilityCommitmentDigest,
}: {
  readonly deploymentFingerprint: string;
  readonly committeeSignersHash: string;
  readonly header: StateQueueHeaderRecord;
  readonly payload: DaPayloadRecord;
  readonly availabilityCommitmentCbor: string;
  readonly availabilityCommitmentDigest: string;
}): DaAttestationContext => ({
  deploymentFingerprint,
  headerHash: header.headerHash,
  payloadHash: payload.payloadSha256,
  availabilityCommitmentCbor,
  availabilityCommitmentDigest,
  committeeSignersHash,
  l1ChainPoint: header.observedChainPoint,
  validation: validationSummaryFromHeader(
    header,
    rootSummaryFromHeader(header, payload.rootSummary),
  ),
});
