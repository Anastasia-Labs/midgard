import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import { Data } from "@lucid-evolution/lucid";

import {
  FieldCarriage,
  FieldPreimageCertificate,
  FieldPreimageCertificateMintRedeemer,
  FieldView,
} from "../dist/index.js";
import {
  goldenChannelEmitter,
  hex,
  parseGoldenChannelArguments,
} from "@al-ft/midgard-core/scripts/golden-channel.mjs";

const scriptDirectory = dirname(fileURLToPath(import.meta.url));
const packageRoot = resolve(scriptDirectory, "..");
export const repositoryRoot = resolve(packageRoot, "../..");

export const generatedJsonPath = join(
  packageRoot,
  "tests/fixtures/native-tx-carriage-wire-v1.generated.json",
);

const { checkOnly } = parseGoldenChannelArguments(
  "usage: node scripts/generate-native-tx-carriage-wire-v1-goldens.mjs [--check]",
);

export const writeOrCheck = goldenChannelEmitter({
  repositoryRoot,
  checkOnly,
});

// ---------------------------------------------------------------------------
// Vector inputs
// ---------------------------------------------------------------------------

const patternBytes = (seed, length) =>
  Buffer.from(
    Array.from({ length }, (_, index) => (seed + index * 7 + 3) & 0xff),
  );

const repeatedByte = (byte, length) => Buffer.alloc(length, byte);

/** Just over the 64-byte Plutus Data chunking boundary. */
const CHUNKED_BYTES = 100;
const BOUNDARY_BYTES = 64;

const compactCbor = patternBytes(0x11, CHUNKED_BYTES);
const witnessSetCompactCbor = patternBytes(0x40, 70);
export const smallCompactCbor = Buffer.from([0xa1, 0x02, 0x03]);
export const smallWitnessSetCompactCbor = Buffer.from([0xb2, 0x04]);

const inlinePreimage = patternBytes(0x90, 80);
const inlinePreimageAtBoundary = patternBytes(0x70, BOUNDARY_BYTES);
const inlinePreimageBelowBoundary = patternBytes(0x60, BOUNDARY_BYTES - 1);
export const emptyFieldPreimage = Buffer.from([0x80]);

const chunkedViewChunkA = patternBytes(0x20, 65);
export const chunkedViewChunkB = Buffer.from([0x01, 0x02, 0x03]);

export const digestA = repeatedByte(0x33, 32);
export const digestB = repeatedByte(0x44, 32);
export const digestC = repeatedByte(0x55, 32);

export const certificateOwner = repeatedByte(0x11, 28);
export const certificateTxId = repeatedByte(0x22, 32);
export const certificateFieldHash = repeatedByte(0x66, 32);

export const vectors = [
  {
    label: "carriage_inline_chunked_preimage",
    aikenType: "FieldCarriageV1",
    schema: FieldCarriage,
    value: { Inline: { preimage: hex(inlinePreimage) } },
  },
  {
    label: "carriage_inline_63_byte_preimage",
    aikenType: "FieldCarriageV1",
    schema: FieldCarriage,
    value: { Inline: { preimage: hex(inlinePreimageBelowBoundary) } },
  },
  {
    label: "carriage_inline_64_byte_preimage",
    aikenType: "FieldCarriageV1",
    schema: FieldCarriage,
    value: { Inline: { preimage: hex(inlinePreimageAtBoundary) } },
  },
  {
    label: "carriage_inline_empty_field",
    aikenType: "FieldCarriageV1",
    schema: FieldCarriage,
    value: { Inline: { preimage: hex(emptyFieldPreimage) } },
  },
  {
    label: "carriage_raw_utxo",
    aikenType: "FieldCarriageV1",
    schema: FieldCarriage,
    value: { RawUtxo: { ref_input_index: 3n } },
  },
  {
    label: "carriage_certified_three_chunks",
    aikenType: "FieldCarriageV1",
    schema: FieldCarriage,
    value: {
      Certified: {
        cert_ref_input_index: 0n,
        chunk_ref_input_indices: [1n, 2n, 3n],
      },
    },
  },
  {
    label: "view_whole_empty_field",
    aikenType: "FieldViewV1",
    schema: FieldView,
    value: {
      Whole: { bytes: hex(emptyFieldPreimage), count: 0n, stride: 40n },
    },
  },
  {
    label: "view_chunked_three_chunk_corner",
    aikenType: "FieldViewV1",
    schema: FieldView,
    value: {
      Chunked: {
        chunks: [hex(chunkedViewChunkA), hex(chunkedViewChunkB)],
        chunk_digests: [hex(digestA), hex(digestB)],
        count: 819n,
        stride: 40n,
      },
    },
  },
  {
    label: "certificate_three_chunk_corner",
    aikenType: "FieldPreimageCertificateV1",
    schema: FieldPreimageCertificate,
    value: {
      owner: hex(certificateOwner),
      tx_id: hex(certificateTxId),
      field_index: 5n,
      field_hash: hex(certificateFieldHash),
      total_length: 32_763n,
      chunk_digests: [hex(digestA), hex(digestB), hex(digestC)],
    },
  },
  {
    label: "mint_redeemer_certify_chunked_arguments",
    aikenType: "FieldPreimageCertificateMintRedeemerV1",
    schema: FieldPreimageCertificateMintRedeemer,
    value: {
      Certify: {
        source_kind: 0n,
        compact_cbor: hex(compactCbor),
        witness_set_compact_cbor: hex(witnessSetCompactCbor),
        chunk_ref_input_indices: [1n, 2n, 3n],
        output_index: 0n,
      },
    },
  },
  {
    label: "mint_redeemer_certify_short_arguments",
    aikenType: "FieldPreimageCertificateMintRedeemerV1",
    schema: FieldPreimageCertificateMintRedeemer,
    value: {
      Certify: {
        source_kind: 0n,
        compact_cbor: hex(smallCompactCbor),
        witness_set_compact_cbor: hex(smallWitnessSetCompactCbor),
        chunk_ref_input_indices: [0n, 1n],
        output_index: 2n,
      },
    },
  },
  {
    label: "mint_redeemer_retire",
    aikenType: "FieldPreimageCertificateMintRedeemerV1",
    schema: FieldPreimageCertificateMintRedeemer,
    value: "Retire",
  },
];

const encodedVector = (label) => {
  const vector = vectors.find((entry) => entry.label === label);
  if (vector === undefined) {
    throw new Error(`no positive vector named ${label}`);
  }
  return Data.to(vector.value, vector.schema);
};

export const withTrailingItem = (label) => `${encodedVector(label)}00`;
