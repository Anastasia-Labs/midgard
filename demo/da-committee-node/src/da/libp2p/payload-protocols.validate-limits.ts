import {
  computeDaSha256Hash,
  type DaMetadataByHeaderResponse,
  type DaPayloadByHeaderResponse,
  type DaPayloadChunkManifest,
  encodeDaPayloadChunkResponseCbor,
  encodeDaPayloadSubmitResponseCbor,
} from "@al-ft/midgard-core/da-transport";

import type { DaPayloadRecord, PayloadRootSet } from "../../domain.js";
import { type CommitteeStore } from "../../store.js";
import { hexToBytes } from "../../utils/hex.js";

export type DaPayloadStatusSummary = {
  readonly validationStatus: DaPayloadRecord["validationStatus"];
  readonly payloadSha256: string;
};

export type DaPayloadMetadataSummary = {
  readonly record: DaPayloadRecord;
  readonly payloadByteLength: number;
};

export type DaLibp2pPayloadProtocolStore = Pick<
  CommitteeStore,
  "getDaPayload" | "saveDaPayload"
> & {
  readonly getDaPayloadStatus?: (
    headerHash: string,
  ) => Promise<DaPayloadStatusSummary | undefined>;
  readonly getDaPayloadMetadata?: (
    headerHash: string,
  ) => Promise<DaPayloadMetadataSummary | undefined>;
};

/** Read-only authority required by the public retained-DA listener. */
export type DaLibp2pPublicRetainedDaPayloadStore = Pick<
  CommitteeStore,
  "getDaPayload"
> & {
  readonly getDaPayloadStatus?: (
    headerHash: string,
  ) => Promise<DaPayloadStatusSummary | undefined>;
  readonly getDaPayloadMetadata?: (
    headerHash: string,
  ) => Promise<DaPayloadMetadataSummary | undefined>;
};

export type DaLibp2pPayloadProtocolLimits = {
  readonly maxPayloadBytes: number;
  readonly maxInlineResponseBytes: number;
  readonly maxChunkBytes: number;
  readonly maxStreamsPerPeer: number;
  readonly requestTimeoutMs: number;
};

export type PreCommitPayloadSignResult =
  | {
      readonly ok: true;
      readonly signatureWitness: Buffer;
      readonly availabilityCommitmentCbor: Buffer;
    }
  | {
      readonly ok: false;
      readonly reasonCode: string;
      readonly retryAfterMs?: number;
    };

export type PreCommitPayloadSigner = (input: {
  readonly headerHash: string;
  readonly payloadBytes: Buffer;
  readonly payloadSha256: string;
  readonly innerBytes?: Buffer;
}) => Promise<PreCommitPayloadSignResult>;

export type DaLibp2pPayloadProtocolHandlersOptions<
  Store extends
    DaLibp2pPublicRetainedDaPayloadStore = DaLibp2pPayloadProtocolStore,
> = {
  readonly deploymentFingerprint: string | Uint8Array;
  readonly store: Store;
  readonly limits?: Partial<DaLibp2pPayloadProtocolLimits>;
  readonly now?: () => Date;
  /**
   * Optional pre-commit signing hook: verifies the inner payload against its
   * embedded header, persists the verified payload and local signature, and
   * returns the 65-byte Ed25519 signature witness + `CommitmentV1` CBOR
   * directly in `DaPayloadSubmitResponse` (publish-before-L1-commit flow).
   */
  readonly preCommitSigner?: PreCommitPayloadSigner;
  /**
   * Where a refused payload-submit over a settled record is reported.
   * Defaults to `console.warn`.
   */
  readonly log?: (message: string) => void;
};

/**
 * What an accepted inline payload-submit has established.
 *
 * This is deliberately only durable retention of a bounded, canonical outer
 * envelope whose raw bytes are SHA-256-bound to the request.  It is not a
 * decoded DA payload and must never be used as an attestation, signing, or
 * proof-artifact eligibility signal.  The watcher owns the sole strict inner
 * payload validation step.
 */
export type RetainedDaPayloadAdmission = {
  readonly payloadSchemaVersion: 1;
  readonly rawEnvelopeSha256: Buffer;
};

export class DaLibp2pPayloadProtocolError extends Error {
  constructor(message: string, options?: ErrorOptions) {
    super(message, options);
    this.name = "DaLibp2pPayloadProtocolError";
  }
}

export type StoredPayloadResolution =
  | { readonly kind: "missing" }
  | { readonly kind: "conflict"; readonly payloadHash: Buffer | null }
  | { readonly kind: "invalid"; readonly reasonCode: string }
  | {
      readonly kind: "found";
      readonly record: DaPayloadRecord;
      readonly payloadBytes: Buffer;
      readonly payloadHash: Buffer;
    };

export const decodeRequest = <T>(decode: () => T, label: string): T => {
  try {
    return decode();
  } catch (cause) {
    throw new DaLibp2pPayloadProtocolError(`invalid ${label}`, { cause });
  }
};

export const validateChunkManifest = (
  manifest: DaPayloadChunkManifest,
  limits: DaLibp2pPayloadProtocolLimits,
):
  | { readonly ok: true }
  | { readonly ok: false; readonly reasonCode: string } => {
  if (manifest.totalBytes === 0) {
    return { ok: false, reasonCode: "empty_payload" };
  }
  if (manifest.totalBytes > limits.maxPayloadBytes) {
    return { ok: false, reasonCode: "payload_too_large" };
  }
  if (manifest.chunkSize === 0) {
    return { ok: false, reasonCode: "zero_chunk_size" };
  }
  if (manifest.chunkSize > limits.maxChunkBytes) {
    return { ok: false, reasonCode: "chunk_too_large" };
  }
  const expectedChunkCount = Math.ceil(
    manifest.totalBytes / manifest.chunkSize,
  );
  if (manifest.chunkHashes.length !== expectedChunkCount) {
    return { ok: false, reasonCode: "chunk_count_mismatch" };
  }
  return { ok: true };
};

export const validateSubmitManifest = (
  request: {
    readonly payloadBytes: Uint8Array | null;
    readonly chunkManifest: DaPayloadChunkManifest | null;
    readonly payloadHash: Buffer;
  },
  limits: DaLibp2pPayloadProtocolLimits,
):
  | { readonly ok: true; readonly reasonCode: "chunked_submit_deferred" }
  | { readonly ok: false; readonly reasonCode: string } => {
  if (request.payloadBytes !== null)
    return { ok: false, reasonCode: "chunked_submit_must_not_inline_bytes" };
  if (request.chunkManifest === null)
    return { ok: false, reasonCode: "missing_chunk_manifest" };
  const manifestCheck = validateChunkManifest(request.chunkManifest, limits);
  if (!manifestCheck.ok) return manifestCheck;
  if (!request.chunkManifest.payloadHash.equals(request.payloadHash))
    return { ok: false, reasonCode: "chunk_manifest_payload_hash_mismatch" };
  return { ok: true, reasonCode: "chunked_submit_deferred" };
};

export const encodeSubmitAccepted = (
  headerHash: Buffer,
  payloadHash: Buffer,
  witness?: {
    readonly signatureWitness: Buffer;
    readonly availabilityCommitmentCbor: Buffer;
  },
): Buffer =>
  encodeDaPayloadSubmitResponseCbor({
    status: "accepted",
    headerHash,
    payloadHash,
    reasonCode: null,
    retryAfterMs: null,
    ...(witness === undefined
      ? {}
      : {
          signatureWitness: witness.signatureWitness,
          availabilityCommitmentCbor: witness.availabilityCommitmentCbor,
        }),
  });

export const encodeSubmitDuplicate = (
  headerHash: Buffer,
  payloadHash: Buffer,
  witness?: {
    readonly signatureWitness: Buffer;
    readonly availabilityCommitmentCbor: Buffer;
  },
): Buffer =>
  encodeDaPayloadSubmitResponseCbor({
    status: "duplicate",
    headerHash,
    payloadHash,
    reasonCode: null,
    retryAfterMs: null,
    ...(witness === undefined
      ? {}
      : {
          signatureWitness: witness.signatureWitness,
          availabilityCommitmentCbor: witness.availabilityCommitmentCbor,
        }),
  });

export const encodeSubmitPreCommitResult = (
  headerHash: Buffer,
  payloadHash: Buffer,
  sameExisting: boolean,
  signed: PreCommitPayloadSignResult,
): Buffer => {
  if (!signed.ok) {
    return encodeDaPayloadSubmitResponseCbor({
      status: signed.retryAfterMs !== undefined ? "deferred" : "rejected",
      headerHash,
      payloadHash,
      reasonCode: signed.reasonCode,
      retryAfterMs: signed.retryAfterMs ?? null,
    });
  }
  const witness = {
    signatureWitness: signed.signatureWitness,
    availabilityCommitmentCbor: signed.availabilityCommitmentCbor,
  };
  return sameExisting
    ? encodeSubmitDuplicate(headerHash, payloadHash, witness)
    : encodeSubmitAccepted(headerHash, payloadHash, witness);
};

export const resolveStoredPayloadRecord = (
  record: DaPayloadRecord | undefined,
  maxPayloadBytes: number,
  optionalHashFn: (value: string | undefined) => Buffer | null,
  normalizeHashFn: (value: string | undefined) => string,
  hasBytes: (record: DaPayloadRecord) => boolean,
): StoredPayloadResolution => {
  if (record === undefined || !hasBytes(record)) return { kind: "missing" };
  if (record.validationStatus === "conflicted") {
    return {
      kind: "conflict",
      payloadHash: optionalHashFn(record.payloadSha256),
    };
  }
  const payloadBytes = payloadBytesFromRecord(record);
  if (payloadBytes === null) {
    return { kind: "invalid", reasonCode: "stored_payload_bytes_malformed" };
  }
  if (payloadBytes.length > maxPayloadBytes) {
    return { kind: "invalid", reasonCode: "stored_payload_too_large" };
  }
  const payloadHash = computeDaSha256Hash(payloadBytes);
  if (payloadHash.toString("hex") !== normalizeHashFn(record.payloadSha256)) {
    return { kind: "invalid", reasonCode: "stored_payload_hash_mismatch" };
  }
  return { kind: "found", record, payloadBytes, payloadHash };
};

export const encodeSubmitConflict = (
  headerHash: Buffer,
  payloadHash: Buffer,
  reasonCode: string,
): Buffer =>
  encodeDaPayloadSubmitResponseCbor({
    status: "conflict",
    headerHash,
    payloadHash,
    reasonCode,
    retryAfterMs: null,
  });

export const sameStoredPayload = (
  record: DaPayloadRecord,
  payloadBytes: Buffer,
  payloadHash: string,
): boolean => {
  if (record.payloadSha256 !== payloadHash) return false;
  if (record.payloadCbor !== undefined && record.payloadCbor.length > 0) {
    return record.payloadCbor.equals(payloadBytes);
  }
  return record.payloadCborHex === payloadBytes.toString("hex");
};

/**
 * Whether a stored record has already been judged against its header.  A
 * payload-submit never writes over such a record: the verified bytes are the
 * ones attestation and availability answers depend on, and a rejected record
 * keeps its verdict rather than being replaced by bytes nothing has checked.
 */
export const isSettledPayload = (record: DaPayloadRecord): boolean =>
  record.validationStatus === "verified" ||
  record.validationStatus === "malformed_da" ||
  record.validationStatus === "root_mismatch";

export const payloadBytesFromRecord = (
  record: DaPayloadRecord,
): Buffer | null => {
  if (record.payloadCbor !== undefined && record.payloadCbor.length > 0) {
    return record.payloadCbor;
  }
  try {
    return hexToBytes(record.payloadCborHex, "stored payload CBOR");
  } catch {
    return null;
  }
};

export const payloadByHeaderAbsentResponse = (
  headerHash: Buffer,
  resolution: Exclude<StoredPayloadResolution, { readonly kind: "found" }>,
): DaPayloadByHeaderResponse => {
  switch (resolution.kind) {
    case "missing":
      return {
        status: "not_found",
        headerHash,
        payloadHash: null,
        payloadBytes: null,
        chunkManifest: null,
        reasonCode: null,
      };
    case "conflict":
      return {
        status: "conflict",
        headerHash,
        payloadHash: resolution.payloadHash,
        payloadBytes: null,
        chunkManifest: null,
        reasonCode: "stored_conflict",
      };
    case "invalid":
      return {
        status: "rejected",
        headerHash,
        payloadHash: null,
        payloadBytes: null,
        chunkManifest: null,
        reasonCode: resolution.reasonCode,
      };
  }
};

export const encodePayloadChunkNotFound = (
  headerHash: Buffer,
  payloadHash: Buffer,
  chunkIndex: number,
): Buffer =>
  encodeDaPayloadChunkResponseCbor({
    status: "not_found",
    headerHash,
    payloadHash,
    chunkIndex,
    chunkBytes: null,
    chunkHash: null,
  });

export const emptyMetadataResponse = (
  headerHash: Buffer,
): Omit<DaMetadataByHeaderResponse, "status"> => ({
  headerHash,
  payloadHash: null,
  payloadSchemaVersion: null,
  payloadBytes: null,
  rootSummaryHash: null,
  proofBundleHash: null,
  transitionTraceRoot: null,
  eventToStepRoot: null,
  retainedUntilSlot: null,
  localStatus: null,
});

export const metadataAbsentResponse = (
  headerHash: Buffer,
  resolution: Exclude<StoredPayloadResolution, { readonly kind: "found" }>,
): DaMetadataByHeaderResponse => {
  switch (resolution.kind) {
    case "missing":
      return {
        ...emptyMetadataResponse(headerHash),
        status: "not_found",
      };
    case "conflict":
      return {
        ...emptyMetadataResponse(headerHash),
        status: "conflict",
        payloadHash: resolution.payloadHash,
      };
    case "invalid":
      return {
        ...emptyMetadataResponse(headerHash),
        status: "rejected",
      };
  }
};

export const localPayloadStatus = (
  record: DaPayloadRecord,
): DaMetadataByHeaderResponse["localStatus"] => {
  switch (record.validationStatus) {
    case "verified":
      return "verified";
    case "conflicted":
      return "conflict";
    case "fetched":
    case "missing_da":
    case "malformed_da":
    case "root_mismatch":
      return "staged";
  }
};

export const rootSummaryHash = (rootSummary: PayloadRootSet): Buffer =>
  computeDaSha256Hash(
    Buffer.concat([
      hexToBytes(rootSummary.utxosRoot, "utxos root", 32),
      hexToBytes(rootSummary.withdrawalsRoot, "withdrawals root", 32),
      hexToBytes(
        rootSummary.forcedTransactionsRoot,
        "forced transactions root",
        32,
      ),
      hexToBytes(rootSummary.transactionsRoot, "transactions root", 32),
      hexToBytes(rootSummary.depositsRoot, "deposits root", 32),
      hexToBytes(rootSummary.transitionTraceRoot, "transition trace root", 32),
      hexToBytes(rootSummary.eventToStepRoot, "event to step root", 32),
    ]),
  );
