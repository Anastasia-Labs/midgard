#!/usr/bin/env node

/**
 * Produces the JSON golden vectors for the DA availability commitment types:
 * the `CommitmentV1` bytes, `commitment_hash_v1`, `attestation_message_v1`, the
 * `ChallengeRecordV1` bytes and `challenge_asset_name_v1`.
 *
 * Emits `demo/midgard-sdk/tests/fixtures/da-commitment-v1.generated.json`,
 * verified by `demo/midgard-sdk/tests/da-golden-vectors.test.ts`.
 *
 * Vectors are regenerated, never hand-edited. The generator needs no built
 * `dist/`: it encodes with `da-vector-support.mjs`, not the SDK codec.
 *
 * usage: node scripts/generate-da-commitment-v1-goldens.mjs
 *          [--check] [--json-out <path>]
 */

import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import {
  assertCommitmentCanonical,
  ATTESTATION_MESSAGE_DOMAIN_V1,
  attestationMessageV1,
  blake2b224,
  blake2b256,
  canonicalTrancheDescriptors,
  CHALLENGE_ASSET_NAME_PREFIX_V1,
  challengeAssetNameV1,
  challengeRecordV1Data,
  commitmentHashV1,
  commitmentV1Data,
  parseGeneratorArguments,
  serialiseData,
  toHex,
  utf8,
} from "./da-vector-support.mjs";
import { goldenChannelEmitter } from "@al-ft/midgard-core/scripts/golden-channel.mjs";

const scriptDirectory = dirname(fileURLToPath(import.meta.url));
const packageRoot = resolve(scriptDirectory, "..");
const repositoryRoot = resolve(packageRoot, "../..");

export const GENERATOR_PATH =
  "demo/midgard-sdk/scripts/generate-da-commitment-v1-goldens.mjs";

export const JSON_PATH = join(
  packageRoot,
  "tests/fixtures/da-commitment-v1.generated.json",
);

const MiB = 1024n * 1024n;

const seeded = (label, suffix, length) =>
  (length === 28 ? blake2b224 : blake2b256)(
    utf8(`midgard-da-commitment-v1-golden/${label}/${suffix}`),
  );

const DEPLOYED_GEOMETRY = Object.freeze({
  chunkByteLength: 14_020n,
  trancheByteLength: 4n * MiB,
  maxTrancheCount: 16n,
});

const VECTOR_SHAPES = [
  {
    label: "tranches_1",
    note: "small payload: one short tranche in the deployed geometry",
    payloadByteLength: 40_000n,
    responseGeometry: DEPLOYED_GEOMETRY,
    outputIndex: 0n,
    openedAt: 1_790_000_000_000n,
    responseWindow: 880_000n,
  },
  {
    label: "tranches_16",
    note: "64 MiB payload in the deployed 4 MiB tranches",
    payloadByteLength: 64n * MiB,
    responseGeometry: DEPLOYED_GEOMETRY,
    outputIndex: 24n,
    openedAt: 1_790_000_600_000n,
    responseWindow: 880_000n,
  },
  {
    label: "tranches_64",
    note: "worst-case widths: 64 MiB payload, 1 MiB tranches, 16-byte chunks; the challenge_record_lovelace measurement shape",
    payloadByteLength: 64n * MiB,
    responseGeometry: {
      chunkByteLength: 16n,
      trancheByteLength: MiB,
      maxTrancheCount: 64n,
    },
    outputIndex: 300n,
    openedAt: 1_790_001_200_000n,
    responseWindow: 259_200_000n,
  },
];

const buildVector = (shape) => {
  const { label } = shape;
  const commitment = {
    version: 1n,
    deploymentIdentity: seeded("shared", "deployment-identity", 28),
    headerHash: seeded(label, "header-hash", 28),
    payloadByteLength: shape.payloadByteLength,
    responseGeometry: shape.responseGeometry,
    trancheDescriptors: canonicalTrancheDescriptors({
      payloadByteLength: shape.payloadByteLength,
      trancheByteLength: shape.responseGeometry.trancheByteLength,
      chunkByteLength: shape.responseGeometry.chunkByteLength,
      hashesFor: (index) => ({
        chunkCommitment: seeded(label, `chunk-commitment/${index}`, 32),
        terminalAccumulator: seeded(label, `terminal-accumulator/${index}`, 32),
      }),
    }),
  };
  assertCommitmentCanonical(commitment);
  const outputReference = {
    transactionId: seeded(label, "challenger-input", 32),
    outputIndex: shape.outputIndex,
  };
  const challengeAssetName = challengeAssetNameV1(outputReference);
  const record = {
    commitment,
    challengeAssetName,
    challenger: seeded(label, "challenger", 28),
    openedAt: shape.openedAt,
    responseDeadline: shape.openedAt + shape.responseWindow,
  };
  const commitmentCbor = serialiseData(commitmentV1Data(commitment));
  const recordCbor = serialiseData(challengeRecordV1Data(record));
  return {
    shape,
    commitment,
    outputReference,
    record,
    commitmentCbor,
    commitmentHash: commitmentHashV1(commitment),
    attestationMessage: attestationMessageV1(commitment),
    recordCbor,
    challengeAssetName,
  };
};

const jsonInt = (value) => {
  const number = Number(value);
  if (!Number.isSafeInteger(number)) {
    throw new Error(`${value} is not a safe JSON integer`);
  }
  return number;
};

const commitmentJson = (commitment) => ({
  version: jsonInt(commitment.version),
  deploymentIdentity: toHex(commitment.deploymentIdentity),
  headerHash: toHex(commitment.headerHash),
  payloadByteLength: jsonInt(commitment.payloadByteLength),
  responseGeometry: {
    chunkByteLength: jsonInt(commitment.responseGeometry.chunkByteLength),
    trancheByteLength: jsonInt(commitment.responseGeometry.trancheByteLength),
    maxTrancheCount: jsonInt(commitment.responseGeometry.maxTrancheCount),
  },
  trancheDescriptors: commitment.trancheDescriptors.map((descriptor) => ({
    trancheIndex: jsonInt(descriptor.trancheIndex),
    startOffset: jsonInt(descriptor.startOffset),
    byteLength: jsonInt(descriptor.byteLength),
    chunkCount: jsonInt(descriptor.chunkCount),
    chunkCommitment: toHex(descriptor.chunkCommitment),
    terminalAccumulator: toHex(descriptor.terminalAccumulator),
  })),
});

const buildJson = (vectors) => ({
  schema: "midgard-da-commitment-v1-goldens",
  generator: GENERATOR_PATH,
  attestationMessageDomain: ATTESTATION_MESSAGE_DOMAIN_V1,
  challengeAssetNamePrefixHex: toHex(utf8(CHALLENGE_ASSET_NAME_PREFIX_V1)),
  vectors: vectors.map((vector) => ({
    label: vector.shape.label,
    note: vector.shape.note,
    trancheCount: vector.commitment.trancheDescriptors.length,
    commitment: commitmentJson(vector.commitment),
    commitmentCborHex: toHex(vector.commitmentCbor),
    commitmentCborByteLength: vector.commitmentCbor.length,
    commitmentHashHex: toHex(vector.commitmentHash),
    attestationMessageHex: toHex(vector.attestationMessage),
    challengeRecord: {
      challengeAssetName: toHex(vector.record.challengeAssetName),
      challenger: toHex(vector.record.challenger),
      openedAt: jsonInt(vector.record.openedAt),
      responseDeadline: jsonInt(vector.record.responseDeadline),
    },
    challengeRecordCborHex: toHex(vector.recordCbor),
    challengeRecordCborByteLength: vector.recordCbor.length,
    outputReference: {
      transactionId: toHex(vector.outputReference.transactionId),
      outputIndex: jsonInt(vector.outputReference.outputIndex),
    },
    challengeAssetNameHex: toHex(vector.challengeAssetName),
  })),
});

export const buildVectors = () => VECTOR_SHAPES.map(buildVector);

export const renderGoldenJson = (vectors) =>
  `${JSON.stringify(buildJson(vectors), null, 2)}\n`;

const main = () => {
  const options = parseGeneratorArguments(
    "usage: node scripts/generate-da-commitment-v1-goldens.mjs [--check] [--json-out <path>]",
    { "--check": false, "--json-out": true },
  );
  const writeOrCheck = goldenChannelEmitter({
    repositoryRoot,
    checkOnly: options["--check"] === true,
  });
  const vectors = buildVectors();
  writeOrCheck(
    options["--json-out"] ? resolve(options["--json-out"]) : JSON_PATH,
    renderGoldenJson(vectors),
  );
};

if (
  process.argv[1] &&
  resolve(process.argv[1]) === fileURLToPath(import.meta.url)
) {
  main();
}
