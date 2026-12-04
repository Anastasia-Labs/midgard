import { createHash } from "node:crypto";
import { readFileSync } from "node:fs";

import { parseL1Origin } from "@al-ft/midgard-core/l1-origin";
import type { ReplicaPublicDaPeer } from "@al-ft/midgard-replica";
import type { Network } from "@lucid-evolution/lucid";

import {
  type MgNodeConfigFile,
  type MgNodeManifestOverrides,
  NETWORK_DEFAULT_MAGIC,
  optionalHash,
  parseDaPeerSpec,
  type RawManifest,
  readDaManifestPeers,
  readNetworkMagicFromNodeConfig,
  requireHash,
  scriptAddressHex,
} from "./manifest-config.helpers.js";

export type {
  MgNodeConfigFile,
  MgNodeManifestOverrides,
} from "./manifest-config.helpers.js";

/**
 * Derives a complete `MgNodeConfigFile` directly from a finalized Midgard
 * contract deployment manifest (`contract-deployment-info.json`) plus local
 * L1-node and optional DA overrides, eliminating manual 20-field JSON config
 * authoring for operators and developers.
 */
export const buildMgNodeConfigFromManifest = (
  overrides: MgNodeManifestOverrides,
): MgNodeConfigFile => {
  const env = overrides.env ?? process.env;
  const raw = JSON.parse(
    readFileSync(overrides.manifestPath, "utf8"),
  ) as RawManifest;
  const network = raw.network as Network;
  if (
    network !== "Mainnet" &&
    network !== "Preprod" &&
    network !== "Preview" &&
    network !== "Custom"
  ) {
    throw new Error(`Unsupported manifest network: ${String(raw.network)}`);
  }
  const contracts = raw.contracts;
  if (!contracts || typeof contracts !== "object") {
    throw new Error("Manifest is missing contracts object");
  }
  const blueprintHash = raw.artifacts?.blueprintHash;
  if (
    typeof blueprintHash !== "string" ||
    !/^[0-9a-f]{64}$/iu.test(blueprintHash)
  ) {
    throw new Error("Manifest is missing artifacts.blueprintHash");
  }
  const oneShotTxHash = raw.hubOracleOneShot?.txHash;
  const oneShotIndex = raw.hubOracleOneShot?.outputIndex;
  if (
    typeof oneShotTxHash !== "string" ||
    !/^[0-9a-f]{64}$/iu.test(oneShotTxHash) ||
    typeof oneShotIndex !== "number" ||
    !Number.isSafeInteger(oneShotIndex) ||
    oneShotIndex < 0
  ) {
    throw new Error("Manifest is missing hubOracleOneShot txHash/outputIndex");
  }
  const hubOracleOneShotOutRef =
    typeof raw.hubOracleOneShot?.outRef === "string"
      ? raw.hubOracleOneShot.outRef
      : `${oneShotTxHash.toLowerCase()}#${oneShotIndex}`;

  const socketPath = overrides.nodeSocketPath ?? env.L1_NODE_SOCKET_PATH;
  const binaryPath =
    overrides.transportBinaryPath ?? env.L1_NODE_TRANSPORT_BINARY_PATH;
  if (!socketPath) {
    throw new Error(
      "Missing Cardano node socket path: pass --node-socket <path> or set L1_NODE_SOCKET_PATH",
    );
  }
  if (!binaryPath) {
    throw new Error(
      "Missing L1 transport binary path: pass --transport-binary <path> or set L1_NODE_TRANSPORT_BINARY_PATH",
    );
  }
  const nodeConfigPath = overrides.nodeConfigPath ?? env.L1_NODE_CONFIG_PATH;
  const networkMagic =
    overrides.networkMagic ??
    (nodeConfigPath
      ? readNetworkMagicFromNodeConfig(nodeConfigPath)
      : undefined) ??
    NETWORK_DEFAULT_MAGIC[network];
  if (networkMagic === undefined) {
    throw new Error(
      "Custom network requires --network-magic <int> or --node-config <path> (or L1_NODE_CONFIG_PATH)",
    );
  }

  const slotConfig = raw.l1SlotConfig;
  if (
    !slotConfig ||
    typeof slotConfig.zeroTime !== "number" ||
    typeof slotConfig.zeroSlot !== "number" ||
    typeof slotConfig.slotLength !== "number"
  ) {
    throw new Error("Manifest is missing l1SlotConfig");
  }

  const originText = overrides.l1Origin ?? env.L1_ORIGIN;
  const resolvedOrigin =
    originText !== undefined && originText.trim().length > 0
      ? (() => {
          const parsed = parseL1Origin(originText, "l1Origin");
          return {
            slot: parsed.slot,
            hash: parsed.blockHash,
            hubOracleOneShotTxHash: oneShotTxHash.toLowerCase(),
            hubOracleOneShotIndex: oneShotIndex,
          };
        })()
      : raw.l1Origin &&
          typeof raw.l1Origin.slot === "number" &&
          typeof raw.l1Origin.blockHash === "string"
        ? {
            slot: raw.l1Origin.slot,
            hash: raw.l1Origin.blockHash.toLowerCase(),
            hubOracleOneShotTxHash: oneShotTxHash.toLowerCase(),
            hubOracleOneShotIndex: oneShotIndex,
          }
        : null;

  const hubOracleMint = requireHash(contracts, "hubOracleMint");
  const stateQueueSpend = requireHash(contracts, "stateQueueSpend");
  const stateQueueMint = requireHash(contracts, "stateQueueMint");
  const correctionLockSpend = requireHash(contracts, "correctionLockSpend");
  const fraudProofSpend = requireHash(contracts, "fraudProofSpend");
  const fraudProofMint = requireHash(contracts, "fraudProofMint");
  const referenceScriptAuthMint = requireHash(
    contracts,
    "referenceScriptAuthMint",
  );
  const daVerifierWithdraw = requireHash(contracts, "daVerifierWithdraw");
  const schedulerPolicyId = requireHash(contracts, "schedulerMint");
  const availabilityChallengeSpend = optionalHash(
    contracts,
    "availabilityChallengeSpend",
  );
  const availabilityChallengeMint = optionalHash(
    contracts,
    "availabilityChallengeMint",
  );
  const daBondPoolSpend = optionalHash(contracts, "daBondPoolSpend");
  const daBondPoolMint = optionalHash(contracts, "daBondPoolMint");
  const availabilityChallengeOpenWithdraw = optionalHash(
    contracts,
    "availabilityChallengeOpenWithdraw",
  );
  const availabilityChallengeSettleWithdraw = optionalHash(
    contracts,
    "availabilityChallengeSettleWithdraw",
  );
  const availabilityChallengeCloseWithdraw = optionalHash(
    contracts,
    "availabilityChallengeCloseWithdraw",
  );
  const availabilityChallengeTimeoutWithdraw = optionalHash(
    contracts,
    "availabilityChallengeTimeoutWithdraw",
  );

  const protocolScriptHashes = {
    hubOracleMint,
    stateQueueSpend,
    stateQueueMint,
    correctionLockSpend,
    fraudProofSpend,
    fraudProofMint,
    referenceScriptAuthMint,
    daVerifierWithdraw,
    ...(availabilityChallengeSpend === undefined
      ? {}
      : { availabilityChallengeSpend }),
    ...(availabilityChallengeMint === undefined
      ? {}
      : { availabilityChallengeMint }),
    ...(daBondPoolSpend === undefined ? {} : { daBondPoolSpend }),
    ...(daBondPoolMint === undefined ? {} : { daBondPoolMint }),
    ...(availabilityChallengeOpenWithdraw === undefined
      ? {}
      : { availabilityChallengeOpenWithdraw }),
    ...(availabilityChallengeSettleWithdraw === undefined
      ? {}
      : { availabilityChallengeSettleWithdraw }),
    ...(availabilityChallengeCloseWithdraw === undefined
      ? {}
      : { availabilityChallengeCloseWithdraw }),
    ...(availabilityChallengeTimeoutWithdraw === undefined
      ? {}
      : { availabilityChallengeTimeoutWithdraw }),
  };
  const authorityDigest =
    typeof raw.consensusProfileDigest === "string" &&
    raw.consensusProfileDigest.length > 0
      ? raw.consensusProfileDigest
      : createHash("sha256")
          .update(JSON.stringify(protocolScriptHashes))
          .digest("hex");

  const depositPolicyId = requireHash(contracts, "depositMint");
  const depositSpendHash = requireHash(contracts, "depositSpend");
  const depositRetentionHash = requireHash(
    contracts,
    "depositHistoryRetentionSpend",
  );
  const depositRetirementHash = requireHash(
    contracts,
    "depositHistoryRetirementWithdraw",
  );
  const withdrawalPolicyId = requireHash(contracts, "withdrawalMint");
  const withdrawalSpendHash = requireHash(contracts, "withdrawalSpend");
  const withdrawalRetentionHash = requireHash(
    contracts,
    "withdrawalHistoryRetentionSpend",
  );
  const withdrawalRetirementHash = requireHash(
    contracts,
    "withdrawalHistoryRetirementWithdraw",
  );
  const forcedOrderPolicyId = requireHash(contracts, "txOrderMint");
  const forcedOrderSpendHash = requireHash(contracts, "txOrderSpend");

  const followedScripts = [
    ...new Set(
      Object.values(contracts)
        .map((entry) => entry?.scriptHash)
        .filter(
          (hash): hash is string =>
            typeof hash === "string" && /^[0-9a-f]{56}$/iu.test(hash),
        )
        .map((hash) => hash.toLowerCase()),
    ),
  ];

  const daManifestPath =
    overrides.daManifestPath ?? env.MIDGARD_DEPLOYMENT_MANIFEST_PATH;
  const fromDaManifest = daManifestPath
    ? readDaManifestPeers(daManifestPath)
    : { daPeers: [] as readonly ReplicaPublicDaPeer[] };
  const explicitPeers = (overrides.daPeers ?? []).map(parseDaPeerSpec);
  const daPeers = [...explicitPeers, ...fromDaManifest.daPeers];
  const celestiaRpcUrl =
    overrides.celestiaRpcUrl ??
    env.CELESTIA_RPC_URL ??
    env.CELESTIA_NODE_RPC_URL;
  const celestiaAuthToken =
    overrides.celestiaAuthToken ??
    env.CELESTIA_AUTH_TOKEN ??
    (env.CELESTIA_AUTH_TOKEN_FILE
      ? readFileSync(env.CELESTIA_AUTH_TOKEN_FILE, "utf8").trim()
      : undefined);

  const timing = raw.deploymentProfile?.timing;
  const geometry = raw.availabilityChallenge?.responseGeometry;
  const minFeeA = overrides.minFeeA ?? env.MIN_FEE_A;
  const minFeeB = overrides.minFeeB ?? env.MIN_FEE_B;

  return {
    deployment: {
      network,
      stateQueueSpend,
      stateQueueMint,
      correctionLockSpend,
      hubOracleMint,
      fraudProofSpend,
      fraudProofMint,
      ...(availabilityChallengeSpend === undefined
        ? {}
        : { availabilityChallengeSpend }),
      ...(availabilityChallengeMint === undefined
        ? {}
        : { availabilityChallengeMint }),
      ...(daBondPoolSpend === undefined ? {} : { daBondPoolSpend }),
      followedScripts,
    },
    observationAuthority: {
      authorityDigest,
      protocolScriptHashes,
      hubOracleOneShotOutRef,
    },
    userEventScripts: {
      depositPolicyId,
      withdrawalPolicyId,
      forcedOrderPolicyId,
      forcedOrderAddressHex: scriptAddressHex(network, forcedOrderSpendHash),
    },
    eventProjection: {
      networkId: network === "Mainnet" ? 1 : 0,
      lists: [
        {
          kind: "deposit",
          policyId: depositPolicyId,
          listAddress: scriptAddressHex(network, depositSpendHash),
          retentionAddress: scriptAddressHex(network, depositRetentionHash),
          retirementScriptHash: depositRetirementHash,
        },
        {
          kind: "withdrawal",
          policyId: withdrawalPolicyId,
          listAddress: scriptAddressHex(network, withdrawalSpendHash),
          retentionAddress: scriptAddressHex(network, withdrawalRetentionHash),
          retirementScriptHash: withdrawalRetirementHash,
        },
      ],
    },
    blueprintHash: blueprintHash.toLowerCase(),
    schedulerPolicyId,
    network,
    automaticRecoveryMaxDepth:
      typeof raw.l1Finality?.automaticRecoveryMaxDepth === "number"
        ? raw.l1Finality.automaticRecoveryMaxDepth
        : 2160,
    releaseDepth:
      typeof raw.l1Finality?.confirmationDepth === "number"
        ? raw.l1Finality.confirmationDepth
        : 10,
    origin: resolvedOrigin,
    node: { binaryPath, socketPath, networkMagic },
    l1SlotConfig: {
      zeroTime: slotConfig.zeroTime,
      zeroSlot: slotConfig.zeroSlot,
      slotLength: slotConfig.slotLength,
    },
    ...(timing &&
    typeof timing.event_wait_ms === "number" &&
    typeof timing.max_validity_range_ms === "number" &&
    typeof timing.ledger_retention_ms === "number" &&
    typeof timing.block_maturity_ms === "number"
      ? {
          retention: {
            eventWaitMs: timing.event_wait_ms,
            maximumAdmissionRangeMs: timing.max_validity_range_ms,
            maximumProtectionWaitMs: timing.event_wait_ms,
            ledgerRetentionMs: timing.ledger_retention_ms,
            maturityMs: timing.block_maturity_ms,
          },
        }
      : {}),
    ...(minFeeA === undefined ? {} : { minFeeA }),
    ...(minFeeB === undefined ? {} : { minFeeB }),
    ...(fromDaManifest.deploymentFingerprint === undefined
      ? {}
      : { deploymentFingerprint: fromDaManifest.deploymentFingerprint }),
    ...(raw.da === undefined ? {} : { da: raw.da }),
    ...(celestiaRpcUrl === undefined ? {} : { celestiaRpcUrl }),
    ...(celestiaAuthToken === undefined ? {} : { celestiaAuthToken }),
    ...(daPeers.length === 0 ? {} : { daPeers }),
    ...(geometry &&
    typeof geometry.chunkByteLength === "number" &&
    typeof geometry.trancheByteLength === "number" &&
    typeof geometry.maxTrancheCount === "number"
      ? {
          daResponseGeometry: {
            chunkByteLength: geometry.chunkByteLength,
            trancheByteLength: geometry.trancheByteLength,
            maxTrancheCount: geometry.maxTrancheCount,
          },
        }
      : {}),
  };
};
