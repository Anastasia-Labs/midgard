import {
  encodeCborArrayRaw,
  encodeCborBytes,
  encodeCborUnsigned,
  readCborArrayHeader,
  readCborBytes,
  readCborUnsigned,
} from "./codec/cbor.js";
import {
  DA_ATTESTATION_MAX_SIGNER_INDEX,
  DA_BLOB_ID_LENGTH,
  DA_BLOB_MAX_BYTES,
  DA_BLOB_MESSAGE_VERSION,
  DA_BLOB_OFFER_MAX_BLOBS,
  DA_BLOCK_MAX_BLOBS,
  DA_BLOCK_MAX_BYTES,
} from "./da-blob.constants.js";
import { failDaWire, readDaWire } from "./da-blob.errors.js";
import {
  checkFieldLength,
  checkGossipSize,
  expectEnd,
  readTuple,
} from "./da-messages.read.js";
import {
  DA_DEPLOYMENT_FINGERPRINT_LENGTH,
  DA_GOSSIP_SIGNATURE_LENGTH,
  DA_HEADER_HASH_LENGTH,
} from "./da-transport.da-libp2p-runtime-manifest.js";

/** A blob a message names: its id and its encoded length. */
export type DaBlobRef = {
  readonly blobId: Uint8Array;
  readonly byteLength: number;
};

/** Blobs the sequencer has cut before it seals the block that lists them. */
export type DaBlobOffer = {
  readonly deploymentFingerprint: Uint8Array;
  readonly blobs: readonly DaBlobRef[];
};

/** A sealed block: its header and its blobs in order. */
export type DaBlockManifest = {
  readonly deploymentFingerprint: Uint8Array;
  readonly header: Uint8Array;
  readonly blobs: readonly DaBlobRef[];
};

export type DaBlockAttestation = {
  readonly headerHash: Uint8Array;
  readonly signerIndex: number;
  readonly signature: Uint8Array;
};

const checkBlobRefs = (
  refs: readonly DaBlobRef[],
  maxCount: number,
  what: string,
): void => {
  if (refs.length < 1 || refs.length > maxCount) {
    failDaWire(
      "blob_count",
      `${what} names 1 to ${maxCount.toString()} blobs, not ${refs.length.toString()}`,
    );
  }
  for (const ref of refs) {
    checkFieldLength(ref.blobId, DA_BLOB_ID_LENGTH, "blob_id");
    if (
      !Number.isInteger(ref.byteLength) ||
      ref.byteLength < 1 ||
      ref.byteLength > DA_BLOB_MAX_BYTES
    ) {
      failDaWire(
        "blob_length",
        `blob length ${ref.byteLength.toString()} is outside 1 to ${DA_BLOB_MAX_BYTES.toString()}`,
      );
    }
  }
};

const checkOffer = (offer: DaBlobOffer): void => {
  checkFieldLength(
    offer.deploymentFingerprint,
    DA_DEPLOYMENT_FINGERPRINT_LENGTH,
    "deployment_fingerprint",
  );
  checkBlobRefs(offer.blobs, DA_BLOB_OFFER_MAX_BLOBS, "offer");
};

const checkManifest = (manifest: DaBlockManifest): void => {
  checkFieldLength(
    manifest.deploymentFingerprint,
    DA_DEPLOYMENT_FINGERPRINT_LENGTH,
    "deployment_fingerprint",
  );
  checkBlobRefs(manifest.blobs, DA_BLOCK_MAX_BLOBS, "manifest");
  const ids = new Set<string>();
  let total = 0;
  for (const ref of manifest.blobs) {
    const id = Buffer.from(ref.blobId).toString("hex");
    if (ids.has(id)) {
      failDaWire("duplicate_blob", `manifest names blob ${id} twice`);
    }
    ids.add(id);
    total += ref.byteLength;
  }
  if (total > DA_BLOCK_MAX_BYTES) {
    failDaWire(
      "block_too_large",
      `manifest blobs total ${total.toString()} bytes, more than ${DA_BLOCK_MAX_BYTES.toString()}`,
    );
  }
};

const checkAttestation = (attestation: DaBlockAttestation): void => {
  checkFieldLength(
    attestation.headerHash,
    DA_HEADER_HASH_LENGTH,
    "header_hash",
  );
  if (
    !Number.isInteger(attestation.signerIndex) ||
    attestation.signerIndex < 0 ||
    attestation.signerIndex > DA_ATTESTATION_MAX_SIGNER_INDEX
  ) {
    failDaWire(
      "signer_index",
      `signer index ${attestation.signerIndex.toString()} is outside 0 to ${DA_ATTESTATION_MAX_SIGNER_INDEX.toString()}`,
    );
  }
  checkFieldLength(
    attestation.signature,
    DA_GOSSIP_SIGNATURE_LENGTH,
    "signature",
  );
};

const VERSION = encodeCborUnsigned(BigInt(DA_BLOB_MESSAGE_VERSION));

const encodeBlobRefs = (refs: readonly DaBlobRef[]): Buffer =>
  encodeCborArrayRaw(
    refs.map((ref) =>
      encodeCborArrayRaw([
        encodeCborBytes(ref.blobId),
        encodeCborUnsigned(BigInt(ref.byteLength)),
      ]),
    ),
  );

const readVersion = (bytes: Uint8Array, offset: number): number => {
  const version = readCborUnsigned(bytes, offset, "version");
  if (version.value !== BigInt(DA_BLOB_MESSAGE_VERSION)) {
    failDaWire(
      "wrong_version",
      `message version ${version.value.toString()} is not ${DA_BLOB_MESSAGE_VERSION.toString()}`,
    );
  }
  return version.nextOffset;
};

/** Reads the blob list's shape; the rules on it run after, on the result. */
const readBlobRefs = (
  bytes: Uint8Array,
  offset: number,
): { readonly refs: DaBlobRef[]; readonly nextOffset: number } => {
  const head = readCborArrayHeader(bytes, offset, "blob list");
  const refs: DaBlobRef[] = [];
  let next = head.nextOffset;
  for (let i = 0; i < head.length; i += 1) {
    next = readTuple(bytes, next, 2, "blob reference");
    const blobId = readCborBytes(bytes, next, "blob_id");
    const byteLength = readCborUnsigned(
      bytes,
      blobId.nextOffset,
      "byte_length",
    );
    // A length past the safe-integer range is already past the blob limit,
    // so the rounding of Number() cannot let one through.
    refs.push({ blobId: blobId.value, byteLength: Number(byteLength.value) });
    next = byteLength.nextOffset;
  }
  return { refs, nextOffset: next };
};

export const encodeDaBlobOffer = (offer: DaBlobOffer): Buffer => {
  checkOffer(offer);
  return encodeCborArrayRaw([
    VERSION,
    encodeCborBytes(offer.deploymentFingerprint),
    encodeBlobRefs(offer.blobs),
  ]);
};

export const decodeDaBlobOffer = (bytes: Uint8Array): DaBlobOffer => {
  checkGossipSize(bytes, "offer");
  const offer = readDaWire(() => {
    let offset = readTuple(bytes, 0, 3, "offer");
    offset = readVersion(bytes, offset);
    const fingerprint = readCborBytes(bytes, offset, "deployment_fingerprint");
    const blobs = readBlobRefs(bytes, fingerprint.nextOffset);
    expectEnd(bytes, blobs.nextOffset, "offer");
    return { deploymentFingerprint: fingerprint.value, blobs: blobs.refs };
  });
  checkOffer(offer);
  return offer;
};

/** Encodes a manifest, refusing one whose message would not fit one gossip
 * message. */
export const encodeDaBlockManifest = (manifest: DaBlockManifest): Buffer => {
  checkManifest(manifest);
  const bytes = encodeCborArrayRaw([
    VERSION,
    encodeCborBytes(manifest.deploymentFingerprint),
    encodeCborBytes(manifest.header),
    encodeBlobRefs(manifest.blobs),
  ]);
  checkGossipSize(bytes, "manifest");
  return bytes;
};

export const decodeDaBlockManifest = (bytes: Uint8Array): DaBlockManifest => {
  checkGossipSize(bytes, "manifest");
  const manifest = readDaWire(() => {
    let offset = readTuple(bytes, 0, 4, "manifest");
    offset = readVersion(bytes, offset);
    const fingerprint = readCborBytes(bytes, offset, "deployment_fingerprint");
    const header = readCborBytes(bytes, fingerprint.nextOffset, "header");
    const blobs = readBlobRefs(bytes, header.nextOffset);
    expectEnd(bytes, blobs.nextOffset, "manifest");
    return {
      deploymentFingerprint: fingerprint.value,
      header: header.value,
      blobs: blobs.refs,
    };
  });
  checkManifest(manifest);
  return manifest;
};

/** Only the proposal carries the signing deadline. The retained manifest can
 * be served by hash across inclusions with different commit times. */
export const encodeDaBlockProposal = (
  manifest: Uint8Array,
  blockTimeMs: bigint,
): Buffer => {
  const proposal = encodeCborArrayRaw([
    encodeCborUnsigned(blockTimeMs),
    manifest,
  ]);
  checkGossipSize(proposal, "proposal");
  return proposal;
};

export const decodeDaBlockProposal = (bytes: Uint8Array) =>
  readDaWire(() => {
    checkGossipSize(bytes, "proposal");
    const offset = readTuple(bytes, 0, 2, "proposal");
    const time = readCborUnsigned(bytes, offset, "block_time");
    const manifestBytes = bytes.subarray(time.nextOffset);
    return {
      ...decodeDaBlockManifest(manifestBytes),
      blockTimeMs: time.value,
      manifestBytes,
    };
  });

export const encodeDaBlockAttestation = (
  attestation: DaBlockAttestation,
): Buffer => {
  checkAttestation(attestation);
  return encodeCborArrayRaw([
    encodeCborBytes(attestation.headerHash),
    encodeCborUnsigned(BigInt(attestation.signerIndex)),
    encodeCborBytes(attestation.signature),
  ]);
};

export const decodeDaBlockAttestation = (
  bytes: Uint8Array,
): DaBlockAttestation => {
  checkGossipSize(bytes, "attestation");
  const attestation = readDaWire(() => {
    const offset = readTuple(bytes, 0, 3, "attestation");
    const headerHash = readCborBytes(bytes, offset, "header_hash");
    const signerIndex = readCborUnsigned(
      bytes,
      headerHash.nextOffset,
      "signer_index",
    );
    const signature = readCborBytes(bytes, signerIndex.nextOffset, "signature");
    expectEnd(bytes, signature.nextOffset, "attestation");
    return {
      headerHash: headerHash.value,
      signerIndex: Number(signerIndex.value),
      signature: signature.value,
    };
  });
  checkAttestation(attestation);
  return attestation;
};
