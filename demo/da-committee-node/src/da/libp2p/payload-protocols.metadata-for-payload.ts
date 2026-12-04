import {
  DaPayloadEnvelopeError,
  decodeDaPayloadEnvelope,
  unwrapDaPayload,
} from "@al-ft/midgard-core/da-payload-envelope";
import {
  computeDaSha256Hash,
  DA_TRANSPORT_LIMITS,
  type DaMetadataByHeaderResponse,
  type DaPayloadChunkManifest,
} from "@al-ft/midgard-core/da-transport";
import * as SDK from "@al-ft/midgard-sdk/da";

import type { DaPayloadRecord } from "../../domain.da-payload-record.js";
import { hasPayloadBytes } from "../../store.committee-store.js";
import { hexToBytes, normalizeHex } from "../../utils/hex.js";
import {
  type DaLibp2pPayloadProtocolStore,
  type DaLibp2pPublicRetainedDaPayloadStore,
  localPayloadStatus,
  metadataAbsentResponse,
  rootSummaryHash,
  sameStoredPayload,
} from "./payload-protocols.validate-limits.js";

const buildFoundMetadataResponse = (
  headerHash: Buffer,
  payloadHash: Buffer,
  payloadByteLength: number,
  record: DaPayloadRecord,
): DaMetadataByHeaderResponse => ({
  status: "found",
  headerHash,
  payloadHash,
  payloadSchemaVersion: 1,
  payloadBytes: payloadByteLength,
  rootSummaryHash:
    record.rootSummary === undefined
      ? null
      : rootSummaryHash(record.rootSummary),
  proofBundleHash: null,
  transitionTraceRoot:
    record.rootSummary === undefined
      ? null
      : hexToBytes(
          record.rootSummary.transitionTraceRoot,
          "transition trace root",
          32,
        ),
  eventToStepRoot:
    record.rootSummary === undefined
      ? null
      : hexToBytes(
          record.rootSummary.eventToStepRoot,
          "event to step root",
          32,
        ),
  retainedUntilSlot: null,
  localStatus: localPayloadStatus(record),
});

/**
 * Serves metadata for an already-verified stored record without pulling its
 * multi-MB `payload_cbor` bytes or recomputing SHA-256. Returns `undefined`
 * when the record is not verified or cannot be served from metadata alone so
 * the caller falls back to the full byte-backed path.
 */
export const tryServeVerifiedMetadata = async (
  store: DaLibp2pPublicRetainedDaPayloadStore,
  headerHash: Buffer,
  acceptedPayloadHashes: readonly Buffer[] | null,
  maxPayloadBytes: number,
): Promise<DaMetadataByHeaderResponse | undefined> => {
  const summary = await store.getDaPayloadMetadata?.(
    headerHash.toString("hex"),
  );
  return summary === undefined
    ? undefined
    : metadataForVerifiedSummary(
        headerHash,
        summary,
        acceptedPayloadHashes,
        maxPayloadBytes,
      );
};

const metadataForVerifiedSummary = (
  headerHash: Buffer,
  summary: {
    readonly record: DaPayloadRecord;
    readonly payloadByteLength: number;
  },
  acceptedPayloadHashes: readonly Buffer[] | null,
  maxPayloadBytes: number,
): DaMetadataByHeaderResponse | undefined => {
  const { record, payloadByteLength } = summary;
  if (
    record.validationStatus !== "verified" ||
    record.payloadSchemaVersion !== Number(SDK.DA_PAYLOAD_VERSION) ||
    payloadByteLength <= 0 ||
    payloadByteLength > maxPayloadBytes
  ) {
    return undefined;
  }
  let payloadHash: Buffer;
  try {
    payloadHash = hexToBytes(record.payloadSha256, "stored payload sha256", 32);
  } catch {
    return undefined;
  }
  if (
    acceptedPayloadHashes !== null &&
    !acceptedPayloadHashes.some((candidate) => candidate.equals(payloadHash))
  ) {
    return {
      ...metadataAbsentResponse(headerHash, { kind: "missing" }),
      status: "conflict",
      payloadHash,
    };
  }
  return buildFoundMetadataResponse(
    headerHash,
    payloadHash,
    payloadByteLength,
    record,
  );
};

export const metadataForPayload = async (
  headerHash: Buffer,
  payloadHash: Buffer,
  payloadBytes: Buffer,
  record: DaPayloadRecord,
): Promise<DaMetadataByHeaderResponse> => {
  // Metadata establishes only that the retained bytes are a valid bounded
  // outer envelope.  Inner DA parsing and header/root validation stay in the
  // watcher so a fetched record cannot be mistaken for a verified payload.
  // Bytes that fail either check are answered as rejected, never by aborting
  // the stream.
  const unservable = metadataAbsentResponse(headerHash, {
    kind: "invalid",
    reasonCode: "stored_payload_bytes_malformed",
  });
  if (record.payloadSchemaVersion !== Number(SDK.DA_PAYLOAD_VERSION)) {
    return unservable;
  }
  try {
    if (record.validationStatus === "verified") {
      if (
        payloadBytes.length === 0 ||
        payloadBytes.length > DA_TRANSPORT_LIMITS.maxPayloadBytes
      ) {
        return unservable;
      }
      const envelope = decodeDaPayloadEnvelope(payloadBytes);
      if (envelope.innerBytes > DA_TRANSPORT_LIMITS.maxPayloadBytes) {
        return unservable;
      }
    } else {
      await unwrapDaPayload(payloadBytes, {
        maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
      });
    }
  } catch (cause) {
    if (cause instanceof DaPayloadEnvelopeError) {
      return unservable;
    }
    throw cause;
  }
  return buildFoundMetadataResponse(
    headerHash,
    payloadHash,
    payloadBytes.length,
    record,
  );
};

export const chunkManifestFor = (
  payloadBytes: Buffer,
  chunkSize: number,
  payloadHash?: Buffer,
): DaPayloadChunkManifest => {
  const chunkHashes: Buffer[] = [];
  for (let offset = 0; offset < payloadBytes.length; offset += chunkSize) {
    chunkHashes.push(
      computeDaSha256Hash(payloadBytes.subarray(offset, offset + chunkSize)),
    );
  }
  return {
    payloadHash: payloadHash ?? computeDaSha256Hash(payloadBytes),
    totalBytes: payloadBytes.length,
    chunkSize,
    chunkHashes,
  };
};

export const containsHash = (
  hashes: readonly Buffer[],
  target: Buffer,
): boolean => hashes.some((hash) => hash.equals(target));

export const optionalHash = (value: string | undefined): Buffer | null => {
  if (value === undefined || value.length === 0) return null;
  try {
    return hexToBytes(value, "payload hash", 32);
  } catch {
    return null;
  }
};

export const normalizeHashOrEmpty = (value: string | undefined): string => {
  if (value === undefined || value.length === 0) return "";
  try {
    return normalizeHex(value, { fieldName: "payload hash", byteLength: 32 });
  } catch {
    return "";
  }
};

export const isStoredChunkPayloadLive = async (
  store: DaLibp2pPublicRetainedDaPayloadStore,
  headerHashHex: string,
  payloadHashHex: string,
): Promise<boolean> => {
  const status =
    store.getDaPayloadStatus !== undefined
      ? await store.getDaPayloadStatus(headerHashHex)
      : await store
          .getDaPayload(headerHashHex)
          .then((record) =>
            record !== undefined && hasPayloadBytes(record)
              ? record
              : undefined,
          );
  return (
    status !== undefined &&
    status.validationStatus !== "conflicted" &&
    normalizeHashOrEmpty(status.payloadSha256) === payloadHashHex
  );
};

export const lookupExistingPayloadForSubmit = async (
  store: DaLibp2pPayloadProtocolStore,
  headerHashHex: string,
  payloadBytes: Buffer,
  payloadHashHex: string,
): Promise<{
  readonly existing: DaPayloadRecord | undefined;
  readonly existingHasBytes: boolean;
  readonly sameExisting: boolean;
}> => {
  if (store.getDaPayloadMetadata !== undefined) {
    const meta = await store.getDaPayloadMetadata(headerHashHex);
    const existing = meta?.record;
    const existingHasBytes = (meta?.payloadByteLength ?? 0) > 0;
    return {
      existing,
      existingHasBytes,
      sameExisting:
        existing !== undefined &&
        existingHasBytes &&
        existing.payloadSha256 === payloadHashHex &&
        meta!.payloadByteLength === payloadBytes.length,
    };
  }
  const existing = await store.getDaPayload(headerHashHex);
  const existingHasBytes = existing !== undefined && hasPayloadBytes(existing);
  return {
    existing,
    existingHasBytes,
    sameExisting:
      existing !== undefined &&
      existingHasBytes &&
      sameStoredPayload(existing, payloadBytes, payloadHashHex),
  };
};
