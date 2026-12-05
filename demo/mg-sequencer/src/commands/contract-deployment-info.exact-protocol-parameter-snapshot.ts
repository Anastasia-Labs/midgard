import {
  DA_RUNTIME_MANIFEST_SCHEMA_VERSION,
  DA_TRANSPORT_LIMITS,
  DA_TRANSPORT_PROTOCOL_VERSION,
  deploymentDaRetentionDays,
} from "@al-ft/midgard-core/da-transport";
import {
  computeDeploymentManifestDaCommitteeSignersHash,
  computeDeploymentManifestJsonDigest,
  type DeploymentManifest,
  type DeploymentManifestCardanoProtocolParameters,
  normalizeDeploymentManifestJsonValue,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import { deriveDeploymentManifestCardanoProtocolParametersFromLedger } from "@al-ft/midgard-l1-follower/protocol-parameters";
import { GENESIS_HEADER_HASH } from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";

import {
  deploymentEconomicsFromEnvironment,
  requiredPositiveIntegerEnvironmentValue,
} from "../environment.js";
import { canonicalSlotConfigForLucid } from "../lucid-time.js";
import { type NodeConfigDep } from "../services/config.make-config.js";
import { NodeConfig } from "../services/index.js";
import { Lucid } from "../services/lucid.js";
import {
  derivedDeploymentL1SlotConfig,
  loadRealBlueprintSha256,
} from "../services/midgard-contracts.load-reference-script-auth-validator.js";
import { deriveOperatorDaParams } from "../transactions/initialization.derive-operator-da-params.js";
import {
  configuredAvailabilityChallenge,
  type DeploymentManifestIdentityContext,
} from "./contract-deployment-info.build-reference-script-out-ref-map.js";

/**
 * The manifest's protocol-parameter identity: the exact snapshot and its
 * digest.
 */
export const cardanoProtocolParametersIdentity = (
  snapshot: DeploymentManifestCardanoProtocolParameters,
): DeploymentManifest["cardanoProtocolParameters"] => ({
  snapshot,
  digest: computeDeploymentManifestJsonDigest(snapshot),
});

/**
 * The protocol-parameter identity from the local node's ledger: its raw
 * `protocol_params` answer, read once, with exact rationals.
 */
export const cardanoProtocolParametersIdentityFromLedger = async (
  readProtocolParametersCbor: () => Promise<Uint8Array>,
): Promise<DeploymentManifest["cardanoProtocolParameters"]> =>
  cardanoProtocolParametersIdentity(
    deriveDeploymentManifestCardanoProtocolParametersFromLedger(
      await readProtocolParametersCbor(),
    ),
  );

/** The Lucid service's reader of the ledger's raw protocol parameters. */
export const ledgerProtocolParametersReader = (
  lucidService: Pick<Lucid, "l1ProtocolParametersCbor">,
): (() => Promise<Uint8Array>) => {
  const read = lucidService.l1ProtocolParametersCbor;
  if (read === undefined)
    throw new Error(
      "The Lucid service has no reader of the local node's protocol parameters",
    );
  return read;
};

/**
 * The DA transport profile the deployment commits to. Its retention window is
 * the canonical deployment horizon, not the node's `RETENTION_DAYS`: that
 * setting only switches local wall-clock pruning (0 disables it) and must
 * itself cover this window.
 */
export const deploymentDaTransportProfile = (
  nodeConfig: Pick<
    NodeConfigDep,
    "MIDGARD_DA_PAYLOAD_ENVELOPE" | "MIDGARD_DA_ZSTD_LEVEL"
  >,
): Extract<
  DeploymentManifestIdentityContext["da"],
  { readonly scheme: "committee-v1" }
>["transportProfile"] => ({
  protocolVersion: DA_TRANSPORT_PROTOCOL_VERSION,
  runtimeManifestSchemaVersion: DA_RUNTIME_MANIFEST_SCHEMA_VERSION,
  envelopeEncoding: nodeConfig.MIDGARD_DA_PAYLOAD_ENVELOPE,
  zstdLevel: nodeConfig.MIDGARD_DA_ZSTD_LEVEL,
  limits: DA_TRANSPORT_LIMITS,
  retentionDays: deploymentDaRetentionDays(),
});

export const buildDeploymentManifestIdentityContext = (
  existingManifest?: DeploymentManifest,
): Effect.Effect<
  DeploymentManifestIdentityContext,
  Error,
  Lucid | NodeConfig
> =>
  Effect.gen(function* () {
    const nodeConfig = yield* NodeConfig;
    const lucidService = yield* Lucid;
    const cardanoProtocolParameters = yield* Effect.tryPromise({
      try: () =>
        cardanoProtocolParametersIdentityFromLedger(
          ledgerProtocolParametersReader(lucidService),
        ),
      catch: (cause) =>
        new Error(
          `Failed to obtain the trusted Cardano protocol-parameter snapshot: ${String(cause)}`,
        ),
    });
    // The manifest records the slot mapping the scripts were derived with:
    // the one Lucid reads through the L1 access, a named network's only when
    // it equals its static one.
    const l1SlotConfig = yield* Effect.try({
      try: () =>
        derivedDeploymentL1SlotConfig(
          nodeConfig.NETWORK,
          canonicalSlotConfigForLucid(lucidService.api),
        ),
      catch: (cause) =>
        new Error(
          `Failed to bind the deployment-manifest L1 slot mapping: ${String(cause)}`,
        ),
    });
    const blueprintHash = yield* loadRealBlueprintSha256();
    const economics = deploymentEconomicsFromEnvironment();
    const genesis = {
      headerHash: GENESIS_HEADER_HASH,
      // Genesis is the empty ledger on every network.
      utxoSetDigest: computeDeploymentManifestJsonDigest(
        normalizeDeploymentManifestJsonValue([], "genesisUtxos"),
      ),
    };
    const daScheme =
      existingManifest?.da.scheme ??
      nodeConfig.MIDGARD_DA_SCHEME ??
      "committee-v1";
    if (daScheme === "celestia-v1") {
      const existingCelestia =
        existingManifest?.da.scheme === "celestia-v1"
          ? existingManifest.da
          : undefined;
      const namespaceHex =
        existingCelestia?.namespaceHex || nodeConfig.MIDGARD_CELESTIA_NAMESPACE;
      if (namespaceHex.length === 0) {
        return yield* Effect.fail(
          new Error(
            "MIDGARD_CELESTIA_NAMESPACE must be set when authoring a celestia-v1 deployment manifest",
          ),
        );
      }
      const authorityKeyHash =
        existingCelestia?.authorityKeyHash ||
        nodeConfig.MIDGARD_CELESTIA_AUTHORITY_KEY_HASH;
      if (authorityKeyHash.length === 0) {
        return yield* Effect.fail(
          new Error(
            "MIDGARD_CELESTIA_AUTHORITY_KEY_HASH or MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE must be set when authoring a celestia-v1 deployment manifest",
          ),
        );
      }
      const disputeBondLovelace =
        existingManifest?.validationDispute.disputeBondLovelace ??
        (yield* Effect.try({
          try: () =>
            requiredPositiveIntegerEnvironmentValue(
              "MIDGARD_DISPUTE_BOND_LOVELACE",
            ),
          catch: (cause) =>
            new Error(
              `Failed to resolve celestia-v1 validation-dispute bond: ${String(cause)}`,
            ),
        }));
      return {
        economics,
        availabilityChallenge: null,
        disputeBondLovelace,
        l1SlotConfig,
        cardanoProtocolParameters,
        genesis,
        da: {
          scheme: "celestia-v1" as const,
          namespaceHex,
          authorityKeyHash,
          maxBlobBytes:
            existingCelestia?.maxBlobBytes ??
            nodeConfig.MIDGARD_CELESTIA_MAX_BLOB_BYTES,
          envelopeEncoding:
            existingCelestia?.envelopeEncoding ??
            nodeConfig.MIDGARD_DA_PAYLOAD_ENVELOPE,
          zstdLevel:
            existingCelestia?.zstdLevel ?? nodeConfig.MIDGARD_DA_ZSTD_LEVEL,
        },
        artifacts: {
          blueprintHash,
        },
      };
    }
    const daParams = yield* deriveOperatorDaParams(nodeConfig).pipe(
      Effect.mapError(
        (cause) =>
          new Error(
            `Failed to derive deployment-manifest DA identity: ${String(cause)}`,
          ),
      ),
    );
    const committeeVkeys = daParams.committee.match(/[0-9a-f]{64}/gu) ?? [];
    if (committeeVkeys.join("") !== daParams.committee) {
      return yield* Effect.fail(
        new Error(
          "Failed to split the packed DA committee into exact 32-byte verification keys",
        ),
      );
    }
    const threshold = Number(daParams.da_threshold);
    if (!Number.isSafeInteger(threshold) || threshold <= 0) {
      return yield* Effect.fail(
        new Error("DA threshold does not fit the V1 manifest integer envelope"),
      );
    }
    return {
      economics,
      availabilityChallenge: configuredAvailabilityChallenge(),
      l1SlotConfig,
      cardanoProtocolParameters,
      genesis,
      da: {
        scheme: "committee-v1",
        committeeVkeys,
        committeeSignersHash:
          computeDeploymentManifestDaCommitteeSignersHash(committeeVkeys),
        threshold,
        transportProfile: deploymentDaTransportProfile(nodeConfig),
      },
      artifacts: {
        blueprintHash,
      },
    };
  });

export const assertOutRefFields = (
  txHash: string,
  outputIndex: number,
): void => {
  if (!/^[0-9a-fA-F]{64}$/.test(txHash)) {
    throw new Error("hubOracleOneShot.txHash must be 32 bytes of hex");
  }
  if (!Number.isSafeInteger(outputIndex) || outputIndex < 0) {
    throw new Error(
      "hubOracleOneShot.outputIndex must be a safe non-negative integer",
    );
  }
};
