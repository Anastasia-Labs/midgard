import type { AvailabilityResponseAdmissionDecision } from "@al-ft/midgard-core";
import {
  DaPayloadEnvelopeError,
  unwrapDaPayload,
} from "@al-ft/midgard-core/da-payload-envelope";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import * as SDK from "@al-ft/midgard-sdk/core";

import { committeePromiseProfileRequired } from "./availability/promise-profile-selection.js";
import type { CommitteeServiceDeps } from "./committee-service.ingest-da-conflict-evidence.js";
import type { PreCommitPayloadSignResult } from "./da/libp2p/payload-protocols.validate-limits.js";
import { DaPayloadValidationError } from "./da/payload.da-payload-validation-error.js";
import { decodeDaPayloadStrict } from "./da/payload.validate-proof-trace-coverage.js";
import { verifyDaPayloadAgainstHeader } from "./da/payload.verify-da-payload-against-header.js";
import type {
  DaSignatureRecord,
  StateQueueHeaderRecord,
} from "./domain.da-payload-record.js";
import {
  classifyDaLocalSigningCommitment,
  deriveExpectedDaAvailabilityCommitment,
  validateDaSignatureRecord,
} from "./peer/signatures.js";
import { signDaAttestation } from "./signer.js";

/**
 * Verifies a pre-commit DA payload envelope against its embedded `HeaderV1`,
 * persists the verified payload and local Ed25519 signature, and returns the
 * 65-byte witness + `CommitmentV1` CBOR directly for inline inclusion in
 * `CommitBlockHeader` (`da_verifier.committee.withdraw`).
 */
export const signPreCommitCommitteePayload = async (
  deps: CommitteeServiceDeps,
  input: {
    readonly headerHash: string;
    readonly payloadBytes: Buffer;
    readonly payloadSha256: string;
    readonly innerBytes?: Buffer;
  },
  observe: (decision: AvailabilityResponseAdmissionDecision) => void,
): Promise<PreCommitPayloadSignResult> => {
  if (
    deps.signer === undefined ||
    deps.signerValidation === undefined ||
    deps.config.signerIndex === undefined
  ) {
    return { ok: false, reasonCode: "signer_not_configured" };
  }
  const allSignatures = await deps.store.listDaSignatures(input.headerHash);
  const localRows = allSignatures.filter(
    (candidate) => candidate.signerIndex === deps.config.signerIndex,
  );
  const validLocalRows = localRows.filter(
    (candidate) =>
      validateDaSignatureRecord({
        body: candidate,
        headerHash: input.headerHash,
        deploymentFingerprint: deps.config.deploymentFingerprint,
        signerValidation: deps.signerValidation,
      }) === undefined,
  );
  // Fast-path exact-match retries before decompressing/rebuilding all 7 MPF
  // tries: `expected` depends only on the wire envelope bytes and sha256.
  const expected = deriveExpectedDaAvailabilityCommitment({
    authority: {
      deploymentIdentity: deps.config.hubOraclePolicyId,
      responseGeometry: deps.config.availabilityChallenge.responseGeometry,
    },
    headerHash: input.headerHash,
    payloadCbor: input.payloadBytes,
    payloadSha256: input.payloadSha256,
  });
  const existing = validLocalRows.find(
    (candidate) =>
      candidate.availabilityCommitmentDigest === expected.commitmentDigest &&
      candidate.payloadHash === input.payloadSha256,
  );
  if (existing !== undefined) {
    return {
      ok: true,
      signatureWitness: Buffer.from(existing.signatureWitness, "hex"),
      availabilityCommitmentCbor: Buffer.from(
        existing.availabilityCommitmentCbor,
        "hex",
      ),
    };
  }
  let resolvedInnerBytes: Buffer;
  if (input.innerBytes !== undefined) {
    resolvedInnerBytes = input.innerBytes;
  } else {
    try {
      const unwrapped = await unwrapDaPayload(input.payloadBytes, {
        maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
      });
      resolvedInnerBytes = unwrapped.innerBytes;
    } catch (cause) {
      return {
        ok: false,
        reasonCode:
          cause instanceof DaPayloadEnvelopeError
            ? cause.reasonCode
            : "payload_envelope_check_failed",
      };
    }
  }
  let decodedPayload: ReturnType<typeof decodeDaPayloadStrict>;
  try {
    decodedPayload = decodeDaPayloadStrict(resolvedInnerBytes);
  } catch {
    return { ok: false, reasonCode: "malformed_da" };
  }
  const decodedHeader: SDK.Header = decodedPayload.block_body.header;
  let verified: Awaited<ReturnType<typeof verifyDaPayloadAgainstHeader>>;
  try {
    verified = await verifyDaPayloadAgainstHeader(
      input.payloadBytes,
      input.headerHash,
      decodedHeader,
      {
        payloadSchemaVersion: 1,
        stateQueueOutRef: "pre-commit#0",
        preDecoded: {
          payloadSha256: input.payloadSha256,
          innerBytes: resolvedInnerBytes,
          payload: decodedPayload,
          skipHeaderComparison: true,
        },
      },
    );
  } catch (cause) {
    return {
      ok: false,
      reasonCode:
        cause instanceof DaPayloadValidationError
          ? cause.code
          : "payload_verification_failed",
    };
  }
  const classification = classifyDaLocalSigningCommitment({
    records: validLocalRows,
    signerIndex: deps.config.signerIndex,
    expectedCommitmentDigest: expected.commitmentDigest,
  });
  if (!classification.maySign) {
    return { ok: false, reasonCode: "conflicting_signed_commitment" };
  }
  const existingPayload = await deps.store.getDaPayload(input.headerHash);
  if (
    existingPayload !== undefined &&
    (existingPayload.validationStatus === "conflicted" ||
      existingPayload.payloadSha256 !== verified.payloadSha256)
  ) {
    return { ok: false, reasonCode: "conflicting_payload_bytes" };
  }
  const now = (deps.now?.() ?? new Date()).toISOString();
  const syntheticRecord: StateQueueHeaderRecord = {
    deploymentFingerprint: deps.config.deploymentFingerprint,
    headerHash: input.headerHash,
    stateQueueOutRef: "pre-commit#0",
    blockAssetName: "",
    header: decodedHeader,
    computedHeaderHash: input.headerHash,
    daCommitment: expected.commitmentDigest,
    availabilityChallenge: null,
    observedChainPoint: {
      providerSource: "libp2p-submit",
      observedAt: now,
    },
    finalized: false,
    status: "attested",
    validationErrors: [],
    updatedAt: now,
  };
  const retirementGuard = deps.store.captureRetirementGuard();
  const required =
    deps.promiseAdmission !== undefined ||
    (await committeePromiseProfileRequired(deps.config, deps.store));
  const result = await deps.promiseAdmission?.check({
    record: syntheticRecord,
    commitment: expected.commitment,
    commitmentDigest: expected.commitmentDigest,
    verifiedPayload: {
      payloadHash: verified.payloadSha256,
      validation: verified.validation,
      payloadCbor: verified.storedPayloadCbor,
    },
  });
  const missing: AvailabilityResponseAdmissionDecision = {
    status: "incomplete_evidence",
    hubOraclePolicyId: deps.config.hubOraclePolicyId,
    candidateHeaderHash: input.headerHash,
    candidateCommitmentDigest: expected.commitmentDigest,
    reason: "finite_runtime_policy_unavailable",
  };
  if (
    required &&
    (result?.decision.status !== "admitted" ||
      result.assertCurrent === undefined)
  ) {
    observe(result?.decision ?? missing);
    return {
      ok: false,
      reasonCode: result?.decision.reason ?? missing.reason,
      retryAfterMs: 5_000,
    };
  }
  try {
    await result?.assertCurrent?.();
  } catch {
    observe({
      ...(result?.decision ?? missing),
      status: "incomplete_evidence",
      reason: "canonical_admission_boundary_changed",
    });
    return {
      ok: false,
      reasonCode: "canonical_admission_boundary_changed",
      retryAfterMs: 1_000,
    };
  }
  deps.store.assertRetirementGuard(retirementGuard, syntheticRecord);
  if (existingPayload === undefined) {
    const saved = await deps.store.saveDaPayload({
      deploymentFingerprint: deps.config.deploymentFingerprint,
      headerHash: input.headerHash,
      payloadSchemaVersion: 1,
      payloadCbor: verified.storedPayloadCbor,
      payloadCborHex: "",
      payloadSha256: verified.payloadSha256,
      sourcePeerId: "libp2p-submit",
      fetchedAt: now,
      payloadFetchStatus: "available",
      verifiedAt: now,
      rootSummary: verified.roots,
      validationStatus: "verified",
    });
    if (saved.validationStatus === "conflicted") {
      return { ok: false, reasonCode: "conflicting_payload_bytes" };
    }
  }
  const signatureWitnessHex = signDaAttestation({
    signer: deps.signer,
    signerIndex: deps.config.signerIndex,
    availabilityCommitment: expected.commitment,
  });
  if (result !== undefined) observe(result.decision);
  const signature: DaSignatureRecord = {
    deploymentFingerprint: deps.config.deploymentFingerprint,
    headerHash: input.headerHash,
    signerIndex: deps.config.signerIndex,
    signatureWitness: signatureWitnessHex,
    availabilityCommitmentCbor: expected.commitmentCbor,
    availabilityCommitmentDigest: expected.commitmentDigest,
    payloadHash: verified.payloadSha256,
    committeeSignersHash: deps.signerValidation.committeeSignersHash,
    signedAt: now,
    broadcastStatus: "local",
    source: "local",
    verifiedAt: now,
    l1ChainPoint: syntheticRecord.observedChainPoint,
    validation: verified.validation,
  };
  await deps.store.saveDaSignature(signature);
  return {
    ok: true,
    signatureWitness: Buffer.from(signatureWitnessHex, "hex"),
    availabilityCommitmentCbor: Buffer.from(expected.commitmentCbor, "hex"),
  };
};
