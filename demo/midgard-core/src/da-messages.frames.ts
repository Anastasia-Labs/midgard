import {
  DA_BLOB_HAVE_MAX_IDS,
  DA_BLOB_ID_LENGTH,
  DA_BLOB_MAX_BYTES,
  DA_GOSSIP_MESSAGE_MAX_BYTES,
} from "./da-blob.constants.js";
import { failDaWire } from "./da-blob.errors.js";
import {
  type DaBlockManifest,
  decodeDaBlockManifest,
  encodeDaBlockManifest,
} from "./da-messages.gossip.js";
import { checkFieldLength, fixedField } from "./da-messages.read.js";
import { DA_HEADER_HASH_LENGTH } from "./da-transport.da-libp2p-runtime-manifest.js";

/** Frame options for the stream codec (`encodeDaStreamFrame`,
 * `decodeDaStreamFrames`) on each of the three protocols. A response's empty
 * frame means `not_found`. */
export const DaBlobProtocolFrames = {
  /** Concatenated blob ids. */
  blobHave: {
    maxFrameBytes: DA_BLOB_HAVE_MAX_IDS * DA_BLOB_ID_LENGTH,
    allowEmpty: false,
  },
  /** One blob id. */
  blobByIdRequest: { maxFrameBytes: DA_BLOB_ID_LENGTH, allowEmpty: false },
  /** The encoded blob, or nothing. */
  blobByIdResponse: { maxFrameBytes: DA_BLOB_MAX_BYTES, allowEmpty: true },
  /** One header hash. */
  manifestByHeaderRequest: {
    maxFrameBytes: DA_HEADER_HASH_LENGTH,
    allowEmpty: false,
  },
  /** The encoded manifest, or nothing. */
  manifestByHeaderResponse: {
    maxFrameBytes: DA_GOSSIP_MESSAGE_MAX_BYTES,
    allowEmpty: true,
  },
} as const;

export type DaLookup<T> =
  | { readonly status: "found"; readonly value: T }
  | { readonly status: "not_found" };

const NOT_FOUND = Buffer.alloc(0);

const checkHaveCount = (count: number): void => {
  if (count < 1 || count > DA_BLOB_HAVE_MAX_IDS) {
    failDaWire(
      "blob_count",
      `a blob-have frame carries 1 to ${DA_BLOB_HAVE_MAX_IDS.toString()} ids, not ${count.toString()}`,
    );
  }
};

export const encodeDaBlobHave = (blobIds: readonly Uint8Array[]): Buffer => {
  checkHaveCount(blobIds.length);
  for (const id of blobIds) {
    checkFieldLength(id, DA_BLOB_ID_LENGTH, "blob_id");
  }
  return Buffer.concat(blobIds);
};

/** The ids of one `blob-have` frame, each a copy. */
export const decodeDaBlobHave = (payload: Uint8Array): Buffer[] => {
  if (payload.length % DA_BLOB_ID_LENGTH !== 0) {
    failDaWire(
      "field_length",
      `blob-have frame of ${payload.length.toString()} bytes is not whole blob ids`,
    );
  }
  const count = payload.length / DA_BLOB_ID_LENGTH;
  checkHaveCount(count);
  const ids: Buffer[] = [];
  for (let i = 0; i < count; i += 1) {
    ids.push(
      Buffer.from(
        payload.subarray(i * DA_BLOB_ID_LENGTH, (i + 1) * DA_BLOB_ID_LENGTH),
      ),
    );
  }
  return ids;
};

export const encodeDaBlobByIdRequest = (blobId: Uint8Array): Buffer =>
  fixedField(blobId, DA_BLOB_ID_LENGTH, "blob_id");

export const decodeDaBlobByIdRequest = (payload: Uint8Array): Buffer =>
  fixedField(payload, DA_BLOB_ID_LENGTH, "blob_id");

const checkBlobPayload = (blob: Uint8Array): void => {
  if (blob.length < 1 || blob.length > DA_BLOB_MAX_BYTES) {
    failDaWire(
      "blob_length",
      `blob of ${blob.length.toString()} bytes is outside 1 to ${DA_BLOB_MAX_BYTES.toString()}`,
    );
  }
};

export const encodeDaBlobByIdResponse = (
  lookup: DaLookup<Uint8Array>,
): Uint8Array => {
  if (lookup.status === "not_found") {
    return NOT_FOUND;
  }
  checkBlobPayload(lookup.value);
  return lookup.value;
};

/** The blob as served. Whether its bytes match the id is the caller's
 * check. */
export const decodeDaBlobByIdResponse = (
  payload: Uint8Array,
): DaLookup<Uint8Array> => {
  if (payload.length === 0) {
    return { status: "not_found" };
  }
  checkBlobPayload(payload);
  return { status: "found", value: payload };
};

export const encodeDaManifestByHeaderRequest = (
  headerHash: Uint8Array,
): Buffer => fixedField(headerHash, DA_HEADER_HASH_LENGTH, "header_hash");

export const decodeDaManifestByHeaderRequest = (payload: Uint8Array): Buffer =>
  fixedField(payload, DA_HEADER_HASH_LENGTH, "header_hash");

export const encodeDaManifestByHeaderResponse = (
  lookup: DaLookup<DaBlockManifest>,
): Buffer =>
  lookup.status === "not_found"
    ? NOT_FOUND
    : encodeDaBlockManifest(lookup.value);

export const decodeDaManifestByHeaderResponse = (
  payload: Uint8Array,
): DaLookup<DaBlockManifest> =>
  payload.length === 0
    ? { status: "not_found" }
    : { status: "found", value: decodeDaBlockManifest(payload) };
