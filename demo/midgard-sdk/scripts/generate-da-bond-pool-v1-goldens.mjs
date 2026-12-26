#!/usr/bin/env node

/**
 * Produces the JSON golden vectors for the pooled DA committee bond and the DA
 * types around it: `DaBondPoolDatum`, the pool's mint and spend redeemers,
 * every arm of `ChallengeStatus` and `ParametersV1` at max_tranche_count 1, 16
 * and 64.
 *
 * Emits `demo/midgard-sdk/tests/fixtures/da-bond-pool-v1.generated.json`,
 * verified by `demo/midgard-sdk/tests/da-golden-vectors.test.ts`.
 *
 * Vectors are regenerated, never hand-edited. The generator needs no built
 * `dist/`: it encodes with `da-vector-support.mjs`, not the SDK codec.
 *
 * usage: node scripts/generate-da-bond-pool-v1-goldens.mjs
 *          [--check] [--json-out <path>]
 */

import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import {
  DA_RESPONSE_CHUNK_BYTES,
  readProfiles,
} from "../../scripts/deployment-profiles.mjs";
import {
  blake2b224,
  blake2b256,
  CHALLENGE_ASSET_NAME_PREFIX_V1,
  concatBytes,
  daBondPoolDatumData,
  daBondPoolMintRedeemerData,
  daBondPoolSpendRedeemerData,
  parametersV1Data,
  parseGeneratorArguments,
  serialiseData,
  stateQueueStatusV1Data,
  toHex,
  utf8,
} from "./da-vector-support.mjs";
import { goldenChannelEmitter } from "@al-ft/midgard-core/scripts/golden-channel.mjs";

const scriptDirectory = dirname(fileURLToPath(import.meta.url));
const packageRoot = resolve(scriptDirectory, "..");
const repositoryRoot = resolve(packageRoot, "../..");

export const GENERATOR_PATH =
  "demo/midgard-sdk/scripts/generate-da-bond-pool-v1-goldens.mjs";

export const JSON_PATH = join(
  packageRoot,
  "tests/fixtures/da-bond-pool-v1.generated.json",
);

const PARAMETERS_PROFILE = "preprod-testing";
const MiB = 1024n * 1024n;
const FULL_PAYLOAD_MAX_BYTES = 64n * MiB;
const INT64_MAX = (1n << 63n) - 1n;

const seeded = (label, length) =>
  (length === 28 ? blake2b224 : blake2b256)(
    utf8(`midgard-da-bond-pool-v1-golden/${label}`),
  );

const ceilDiv = (numerator, denominator) =>
  (numerator + denominator - 1n) / denominator;

const withCbor = (shapes, key, toData) =>
  shapes.map((shape) => ({
    ...shape,
    cbor: serialiseData(toData(shape[key])),
  }));

const jsonValue = (value) => {
  if (typeof value === "bigint") return value.toString();
  if (value instanceof Uint8Array) return toHex(value);
  if (value !== null && typeof value === "object") {
    return Object.fromEntries(
      Object.entries(value).map(([key, inner]) => [key, jsonValue(inner)]),
    );
  }
  return value;
};

const jsonVectors = (vectors, key) =>
  vectors.map((vector) => ({
    label: vector.label,
    ...(vector.note === undefined ? {} : { note: vector.note }),
    [key]: jsonValue(vector[key]),
    cborHex: toHex(vector.cbor),
  }));

// ---------------------------------------------------------------------------
// Vector shapes
// ---------------------------------------------------------------------------

const POOL_DATUMS = [
  { label: "pool_datum_bonded", note: "Bonded", datum: { kind: "Bonded" } },
  {
    label: "pool_datum_withdrawing_zero",
    note: "Withdrawing at unlock_at 0",
    datum: { kind: "Withdrawing", unlockAt: 0n },
  },
  {
    label: "pool_datum_withdrawing_small",
    note: "Withdrawing at a small unlock_at (a 3-byte CBOR integer)",
    datum: { kind: "Withdrawing", unlockAt: 1_000n },
  },
  {
    label: "pool_datum_withdrawing_posix_ms",
    note: "Withdrawing at a realistic POSIX-millisecond unlock_at (a 9-byte CBOR integer)",
    datum: { kind: "Withdrawing", unlockAt: 1_790_002_340_000n },
  },
  {
    label: "pool_datum_withdrawing_large",
    note: "Withdrawing at the largest signed 64-bit unlock_at",
    datum: { kind: "Withdrawing", unlockAt: INT64_MAX },
  },
];

const POOL_MINT_REDEEMERS = [
  {
    label: "pool_mint_init_pool",
    note: "InitPool",
    redeemer: { kind: "InitPool", outputIndex: 2n },
  },
];

const POOL_SPEND_REDEEMERS = [
  {
    label: "pool_spend_top_up",
    redeemer: { kind: "TopUp", outputIndex: 1n },
  },
  {
    label: "pool_spend_slash",
    redeemer: {
      kind: "Slash",
      hubOracleRefInputIndex: 2n,
      stateQueueMintRedeemerIndex: 5n,
      correctionLockInputIndex: 7n,
      outputIndex: 11n,
    },
  },
  {
    label: "pool_spend_begin_withdraw",
    redeemer: {
      kind: "BeginWithdraw",
      daParamsRefInputIndex: 1n,
      outputIndex: 4n,
    },
  },
  {
    label: "pool_spend_cancel_withdraw",
    redeemer: {
      kind: "CancelWithdraw",
      daParamsRefInputIndex: 1n,
      outputIndex: 4n,
    },
  },
  {
    label: "pool_spend_complete_withdraw",
    redeemer: {
      kind: "CompleteWithdraw",
      amount: 45_000_000_000_000_000n,
      daParamsRefInputIndex: 3n,
      outputIndex: 6n,
    },
  },
];

const STATUSES = [
  {
    label: "status_challenged",
    status: {
      kind: "Challenged",
      challengeAssetName: concatBytes(
        utf8(CHALLENGE_ASSET_NAME_PREFIX_V1),
        seeded("challenged/challenge-asset-name", 28),
      ),
    },
  },
  {
    label: "status_published",
    status: {
      kind: "Published",
      terminalCommitment: seeded("published/terminal-commitment", 32),
    },
  },
];

const DEPLOYMENT_AMOUNTS = Object.freeze({
  challengerBondLovelace: 10_000_000_000n,
  maxOpenFeeLovelace: 500_000n,
  maxPublicationFeeLovelace: 500_000n,
  maxSettlementFeeLovelace: 500_000n,
  maxCloseFeeLovelace: 1_000_000n,
  maxTimeoutFeeLovelace: 1_200_000n,
});

const PARAMETER_TRANCHE_COUNTS = [1n, 16n, 64n];

const profileAmounts = () => {
  const profile = readProfiles()[PARAMETERS_PROFILE];
  const bond = profile.da_bond;
  return {
    daBondLovelace: BigInt(bond.da_bond_lovelace),
    daSlashPenaltyLovelace: BigInt(bond.da_slash_penalty_lovelace),
    daBondMinTopUpLovelace: BigInt(bond.da_bond_min_top_up_lovelace),
    daBondPoolFloorLovelace: BigInt(bond.da_bond_pool_floor_lovelace),
    challengeRecordLovelace: BigInt(bond.challenge_record_lovelace),
  };
};

const assertFeeReserveCovered = (parameters) => {
  const { chunkByteLength, trancheByteLength, maxTrancheCount } =
    parameters.responseGeometry;
  let publications = 0n;
  for (
    let offset = 0n;
    offset < FULL_PAYLOAD_MAX_BYTES;
    offset += trancheByteLength
  ) {
    const remaining = FULL_PAYLOAD_MAX_BYTES - offset;
    publications += ceilDiv(
      remaining < trancheByteLength ? remaining : trancheByteLength,
      chunkByteLength,
    );
  }
  const terminal =
    parameters.maxCloseFeeLovelace > parameters.maxTimeoutFeeLovelace
      ? parameters.maxCloseFeeLovelace
      : parameters.maxTimeoutFeeLovelace;
  if (
    publications * parameters.maxPublicationFeeLovelace +
      maxTrancheCount * parameters.maxSettlementFeeLovelace +
      terminal >=
    parameters.challengerBondLovelace
  ) {
    throw new Error(
      `ParametersV1 at max_tranche_count ${maxTrancheCount} does not cover its fee reserve`,
    );
  }
};

const parameterShapes = () => {
  const amounts = profileAmounts();
  return PARAMETER_TRANCHE_COUNTS.map((maxTrancheCount) => {
    const parameters = {
      responseGeometry: {
        chunkByteLength: BigInt(DA_RESPONSE_CHUNK_BYTES),
        trancheByteLength: FULL_PAYLOAD_MAX_BYTES / maxTrancheCount,
        maxTrancheCount,
      },
      daBondLovelace: amounts.daBondLovelace,
      challengerBondLovelace: DEPLOYMENT_AMOUNTS.challengerBondLovelace,
      maxOpenFeeLovelace: DEPLOYMENT_AMOUNTS.maxOpenFeeLovelace,
      maxPublicationFeeLovelace: DEPLOYMENT_AMOUNTS.maxPublicationFeeLovelace,
      maxSettlementFeeLovelace: DEPLOYMENT_AMOUNTS.maxSettlementFeeLovelace,
      maxCloseFeeLovelace: DEPLOYMENT_AMOUNTS.maxCloseFeeLovelace,
      maxTimeoutFeeLovelace: DEPLOYMENT_AMOUNTS.maxTimeoutFeeLovelace,
      daSlashPenaltyLovelace: amounts.daSlashPenaltyLovelace,
      daBondMinTopUpLovelace: amounts.daBondMinTopUpLovelace,
      daBondPoolFloorLovelace: amounts.daBondPoolFloorLovelace,
      challengeRecordLovelace: amounts.challengeRecordLovelace,
    };
    assertFeeReserveCovered(parameters);
    return {
      label: `parameters_tranches_${maxTrancheCount}`,
      note: `${PARAMETERS_PROFILE} amounts, ${FULL_PAYLOAD_MAX_BYTES / maxTrancheCount / MiB} MiB tranches, max_tranche_count ${maxTrancheCount}`,
      parameters,
    };
  });
};

export const buildVectors = () => ({
  poolDatums: withCbor(POOL_DATUMS, "datum", daBondPoolDatumData),
  poolMintRedeemers: withCbor(
    POOL_MINT_REDEEMERS,
    "redeemer",
    daBondPoolMintRedeemerData,
  ),
  poolSpendRedeemers: withCbor(
    POOL_SPEND_REDEEMERS,
    "redeemer",
    daBondPoolSpendRedeemerData,
  ),
  statuses: withCbor(STATUSES, "status", stateQueueStatusV1Data),
  parameters: withCbor(parameterShapes(), "parameters", parametersV1Data),
});

const buildJson = (vectors) => ({
  schema: "midgard-da-bond-pool-v1-goldens",
  generator: GENERATOR_PATH,
  parametersProfile: PARAMETERS_PROFILE,
  integerEncoding: "decimal strings",
  poolDatums: jsonVectors(vectors.poolDatums, "datum"),
  poolMintRedeemers: jsonVectors(vectors.poolMintRedeemers, "redeemer"),
  poolSpendRedeemers: jsonVectors(vectors.poolSpendRedeemers, "redeemer"),
  statuses: jsonVectors(vectors.statuses, "status"),
  parameters: jsonVectors(vectors.parameters, "parameters"),
});

export const renderGoldenJson = (vectors) =>
  `${JSON.stringify(buildJson(vectors), null, 2)}\n`;

const main = () => {
  const options = parseGeneratorArguments(
    "usage: node scripts/generate-da-bond-pool-v1-goldens.mjs [--check] [--json-out <path>]",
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
