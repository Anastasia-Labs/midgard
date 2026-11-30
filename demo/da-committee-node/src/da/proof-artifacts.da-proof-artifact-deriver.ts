import { unwrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import {
  computeDaSha256Hash,
  DA_TRANSPORT_LIMITS,
  daDeploymentFingerprintFromHex,
  type DaEventToStepByEventRequest,
  type DaEventToStepByEventResponse,
  type DaProofBundleByHeaderRequest,
  type DaProofBundleByHeaderResponse,
  type DaTraceStepByIndexRequest,
  type DaTraceStepByIndexResponse,
  normalizeDaDeploymentFingerprintHex,
} from "@al-ft/midgard-core/da-transport";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data as LucidData } from "@lucid-evolution/lucid";

import type { DaPayloadRecord } from "../domain.js";
import { hexToBytes } from "../utils/hex.js";
import { type DaPayloadRootSet } from "./payload.js";
import {
  buildCountedRoot,
  type DaProofArtifactDerivation,
  type DaProofArtifactDeriverOptions,
  type DaProofArtifactReasonCode,
  type DaProofArtifactStore,
  decodeCanonicalEventKey,
  decodeData,
  encodeProofBundle,
  rawEntries,
  rejectedProofBundleResponse,
} from "./proof-artifacts.da-proof-artifact-reason-code.js";
import {
  buildEventToStepMembershipProof,
  buildEventToStepNonMembershipProof,
  encodeData,
  membershipProof,
} from "./proof-artifacts.reconstruct-trace-proofs.js";

type ResolvedVerifiedPayload =
  | { readonly kind: "missing" }
  | {
      readonly kind: "rejected";
      readonly reasonCode: DaProofArtifactReasonCode;
    }
  | {
      readonly kind: "found";
      readonly headerHash: Buffer;
      readonly payloadHash: Buffer;
      readonly rootSummary: DaPayloadRootSet;
      readonly payload: SDKDa.DaPayload;
    };

export class DaProofArtifactDeriver {
  private readonly deploymentFingerprint: string;
  private readonly deploymentFingerprintBytes: Buffer;
  private readonly store: DaProofArtifactStore;

  constructor(options: DaProofArtifactDeriverOptions) {
    this.deploymentFingerprint = normalizeDaDeploymentFingerprintHex(
      options.deploymentFingerprint,
    );
    this.deploymentFingerprintBytes = daDeploymentFingerprintFromHex(
      this.deploymentFingerprint,
    );
    this.store = options.store;
  }

  async proofBundleByHeader(
    request: DaProofBundleByHeaderRequest,
  ): Promise<DaProofArtifactDerivation<DaProofBundleByHeaderResponse>> {
    const headerHash = request.headerHash;
    if (!this.matchesDeployment(request.deploymentFingerprint)) {
      return {
        reasonCode: "deployment_fingerprint_mismatch",
        response: rejectedProofBundleResponse(
          headerHash,
          "deployment_fingerprint_mismatch",
        ),
      };
    }
    const resolution = await this.resolveVerifiedPayload(headerHash);
    if (resolution.kind === "missing") {
      return {
        reasonCode: "stored_payload_not_found",
        response: {
          status: "not_found",
          headerHash,
          proofBundleHash: null,
          proofBundleBytes: null,
          chunkManifest: null,
          reasonCode: "stored_payload_not_found",
        },
      };
    }
    if (resolution.kind === "rejected") {
      return {
        reasonCode: resolution.reasonCode,
        response: rejectedProofBundleResponse(
          headerHash,
          resolution.reasonCode,
        ),
      };
    }
    const proofBundleBytes = encodeProofBundle({
      headerHash: resolution.headerHash,
      payloadHash: resolution.payloadHash,
      rootSummary: resolution.rootSummary,
      countSummary: resolution.payload.block_body.counts,
    });
    const proofBundleHash = computeDaSha256Hash(proofBundleBytes);
    if (proofBundleBytes.length > request.maxInlineBytes) {
      return {
        reasonCode: "proof_bundle_too_large_for_inline_response",
        response: {
          status: "rejected",
          headerHash,
          proofBundleHash,
          proofBundleBytes: null,
          chunkManifest: null,
          reasonCode: "proof_bundle_too_large_for_inline_response",
        },
      };
    }
    return {
      reasonCode: null,
      response: {
        status: "found_inline",
        headerHash,
        proofBundleHash,
        proofBundleBytes,
        chunkManifest: null,
        reasonCode: null,
      },
    };
  }

  async traceStepByIndex(
    request: DaTraceStepByIndexRequest,
  ): Promise<DaProofArtifactDerivation<DaTraceStepByIndexResponse>> {
    const absentResponse = (
      status: DaTraceStepByIndexResponse["status"],
    ): DaTraceStepByIndexResponse => ({
      status,
      headerHash: request.headerHash,
      stepIndex: request.stepIndex,
      transitionStepBytes: null,
      membershipProofBytes: null,
    });
    if (!this.matchesDeployment(request.deploymentFingerprint)) {
      return {
        reasonCode: "deployment_fingerprint_mismatch",
        response: absentResponse("rejected"),
      };
    }
    const resolution = await this.resolveVerifiedPayload(request.headerHash);
    if (resolution.kind === "missing") {
      return {
        reasonCode: "stored_payload_not_found",
        response: absentResponse("not_found"),
      };
    }
    if (resolution.kind === "rejected") {
      return {
        reasonCode: resolution.reasonCode,
        response: absentResponse("rejected"),
      };
    }
    const targetStepIndex = BigInt(request.stepIndex);
    const targetKeyHex = LucidData.to(
      targetStepIndex as never,
      LucidData.Integer() as never,
    );
    const rawEntry = resolution.payload.block_body.transition_trace.find(
      ([keyHex]) => keyHex === targetKeyHex,
    );
    if (rawEntry === undefined) {
      return {
        reasonCode: "trace_step_not_found",
        response: absentResponse("not_found"),
      };
    }
    try {
      const [keyHex, valueHex] = rawEntry;
      const entry = {
        key: targetStepIndex,
        value: decodeData<SDK.TransitionStep>(
          valueHex,
          SDK.TransitionStepSchema,
        ),
        keyBytes: Buffer.from(keyHex, "hex"),
        valueBytes: Buffer.from(valueHex, "hex"),
      };
      const transitionTraceRoot = await buildCountedRoot(
        SDK.ROOT_DOMAINS.transitionTrace,
        rawEntries(
          "transition_trace",
          resolution.payload.block_body.transition_trace,
        ),
      );
      const proof = await membershipProof(transitionTraceRoot, entry);
      return {
        reasonCode: null,
        response: {
          status: "found",
          headerHash: request.headerHash,
          stepIndex: request.stepIndex,
          transitionStepBytes: entry.valueBytes,
          membershipProofBytes: encodeData(
            proof,
            SDK.TransitionTraceMembershipProofSchema,
          ),
        },
      };
    } catch {
      return {
        reasonCode: "witness_construction_failed",
        response: absentResponse("rejected"),
      };
    }
  }

  async eventToStepByEvent(
    request: DaEventToStepByEventRequest,
  ): Promise<DaProofArtifactDerivation<DaEventToStepByEventResponse>> {
    const absentResponse = (
      status: DaEventToStepByEventResponse["status"],
    ): DaEventToStepByEventResponse => ({
      status,
      headerHash: request.headerHash,
      eventKey: request.eventKey,
      eventToStepEntryBytes: null,
      membershipOrNonmembershipProofBytes: null,
    });
    if (!this.matchesDeployment(request.deploymentFingerprint)) {
      return {
        reasonCode: "deployment_fingerprint_mismatch",
        response: absentResponse("rejected"),
      };
    }
    const eventKey = decodeCanonicalEventKey(request.eventKey);
    if (eventKey === null) {
      return {
        reasonCode: "event_key_malformed",
        response: absentResponse("rejected"),
      };
    }
    const resolution = await this.resolveVerifiedPayload(request.headerHash);
    if (resolution.kind === "missing") {
      return {
        reasonCode: "stored_payload_not_found",
        response: absentResponse("not_found"),
      };
    }
    if (resolution.kind === "rejected") {
      return {
        reasonCode: resolution.reasonCode,
        response: absentResponse("rejected"),
      };
    }
    const eventKeyHex = request.eventKey.toString("hex");
    const rawEntry = resolution.payload.block_body.event_to_step.find(
      ([keyHex]) => keyHex === eventKeyHex,
    );
    try {
      const eventToStepRoot = await buildCountedRoot(
        SDK.ROOT_DOMAINS.eventToStep,
        rawEntries(
          "event_to_step",
          resolution.payload.block_body.event_to_step,
        ),
      );
      const entry =
        rawEntry === undefined
          ? undefined
          : {
              key: eventKey,
              value: decodeData<SDK.EventToStepValue>(
                rawEntry[1],
                SDK.EventToStepValueSchema,
              ),
              keyBytes: Buffer.from(rawEntry[0], "hex"),
              valueBytes: Buffer.from(rawEntry[1], "hex"),
            };
      const proof =
        entry === undefined
          ? await buildEventToStepNonMembershipProof(eventToStepRoot, eventKey)
          : await buildEventToStepMembershipProof(eventToStepRoot, entry);
      return {
        reasonCode: entry === undefined ? "event_to_step_not_found" : null,
        response: {
          status: "found",
          headerHash: request.headerHash,
          eventKey: request.eventKey,
          eventToStepEntryBytes: entry?.valueBytes ?? null,
          membershipOrNonmembershipProofBytes: encodeData(
            proof,
            SDK.EventToStepProofSchema,
          ),
        },
      };
    } catch {
      return {
        reasonCode: "witness_construction_failed",
        response: absentResponse("rejected"),
      };
    }
  }

  private async resolveVerifiedPayload(
    headerHash: Buffer,
  ): Promise<ResolvedVerifiedPayload> {
    const headerHashHex = headerHash.toString("hex");
    const record = await this.store.getDaPayload(headerHashHex);
    if (record === undefined) {
      return { kind: "missing" };
    }
    const recordCheck = this.validateRecordEnvelope(record);
    if (recordCheck !== null) {
      return { kind: "rejected", reasonCode: recordCheck };
    }
    const committedHeader = await this.store.getStateQueueHeader(headerHashHex);
    if (committedHeader === undefined) {
      return { kind: "rejected", reasonCode: "committed_header_missing" };
    }
    if (committedHeader.deploymentFingerprint !== this.deploymentFingerprint) {
      return {
        kind: "rejected",
        reasonCode: "record_deployment_fingerprint_mismatch",
      };
    }
    let payload: SDKDa.DaPayload;
    try {
      const payloadBytes = hexToBytes(
        record.payloadCborHex,
        "stored payload CBOR",
      );
      if (payloadBytes.length === 0) {
        return {
          kind: "rejected",
          reasonCode: "stored_payload_bytes_malformed",
        };
      }
      const unwrapped = await unwrapDaPayload(payloadBytes, {
        maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
      });
      payload = SDKDa.decodeDaPayload(unwrapped.innerBytes);
    } catch {
      return { kind: "rejected", reasonCode: "stored_payload_malformed" };
    }
    return {
      kind: "found",
      headerHash: Buffer.from(headerHashHex, "hex"),
      payloadHash: Buffer.from(record.payloadSha256, "hex"),
      rootSummary: record.rootSummary as DaPayloadRootSet,
      payload,
    };
  }

  private validateRecordEnvelope(
    record: DaPayloadRecord,
  ): DaProofArtifactReasonCode | null {
    if (record.validationStatus !== "verified") {
      return "stored_payload_not_verified";
    }
    if (record.rootSummary === undefined) {
      return "stored_root_summary_missing";
    }
    if (record.deploymentFingerprint !== this.deploymentFingerprint) {
      return "record_deployment_fingerprint_mismatch";
    }
    return null;
  }

  private matchesDeployment(value: Buffer): boolean {
    return value.equals(this.deploymentFingerprintBytes);
  }
}
