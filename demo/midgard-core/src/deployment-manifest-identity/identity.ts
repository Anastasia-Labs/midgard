import { bytesToHex } from "@noble/hashes/utils.js";

import {
  isMidgardConsensusProfile,
  MIDGARD_CONSENSUS_PROFILE_DIGEST,
  MIDGARD_DEPLOYMENT_MANIFEST_SCHEMA_VERSION,
} from ".././consensus-profile.js";
import {
  resolveKnownDeploymentProfileBinding,
  SELECTED_DEPLOYMENT_PROFILE,
  verifyDeploymentProfileBinding,
} from ".././deployment-profile.js";
import { parseL1OriginRecord } from ".././l1-origin.js";
import {
  formatL1SlotConfig,
  l1SlotConfigsEqual,
  NAMED_NETWORK_L1_SLOT_CONFIGS,
  parseL1SlotConfig,
} from ".././l1-slot-config.js";
import { prototypeOf } from ".././narrowing.js";
import { sha256 } from ".././sha256.js";
import {
  parseDeploymentManifestAvailabilityChallenge,
  parseDeploymentManifestEconomics,
} from "./availability.js";
import { requireRecord } from "./primitives.js";
import {
  DEPLOYMENT_MANIFEST_OPTIONAL_ROOT_KEYS,
  DEPLOYMENT_MANIFEST_ROOT_KEYS,
  type DeploymentManifest,
  type DeploymentManifestJsonValue,
} from "./types.js";

export const normalizeDeploymentManifestJsonValueInternal = (
  value: unknown,
  field: string,
  stringifyBigInt: boolean,
): DeploymentManifestJsonValue => {
  if (
    value === null ||
    typeof value === "boolean" ||
    typeof value === "string"
  ) {
    return value;
  }
  if (typeof value === "bigint") {
    if (stringifyBigInt) {
      return value.toString(10);
    }
    throw new Error(`${field} must contain only JSON-safe values`);
  }
  if (typeof value === "number") {
    if (!Number.isFinite(value)) {
      throw new Error(`${field} must contain only finite numbers`);
    }
    return value;
  }
  if (Array.isArray(value)) {
    return value.map((entry, index) =>
      normalizeDeploymentManifestJsonValueInternal(
        entry,
        `${field}[${index.toString()}]`,
        stringifyBigInt,
      ),
    );
  }
  if (typeof value !== "object" || value === null) {
    throw new Error(`${field} must contain only JSON-safe values`);
  }
  const prototype = prototypeOf(value);
  if (prototype !== Object.prototype && prototype !== null) {
    throw new Error(`${field} must contain only plain records`);
  }
  if (Reflect.ownKeys(value).length !== Object.keys(value).length) {
    throw new Error(`${field} must contain only string keys`);
  }
  return Object.fromEntries(
    Object.entries(value as Record<string, unknown>).map(([key, entry]) => {
      if (entry === undefined) {
        throw new Error(`${field}.${key} must not be undefined`);
      }
      return [
        key,
        normalizeDeploymentManifestJsonValueInternal(
          entry,
          `${field}.${key}`,
          stringifyBigInt,
        ),
      ];
    }),
  );
};

export const normalizeDeploymentManifestJsonValue = (
  value: unknown,
  field = "value",
): DeploymentManifestJsonValue =>
  normalizeDeploymentManifestJsonValueInternal(
    value,
    `Deployment manifest ${field}`,
    true,
  );

export const stableJson = (value: DeploymentManifestJsonValue): string => {
  if (value === null || typeof value !== "object") {
    return JSON.stringify(value);
  }
  if (Array.isArray(value)) {
    return `[${value.map(stableJson).join(",")}]`;
  }
  const entries = Object.entries(value).sort(([left], [right]) =>
    left < right ? -1 : left > right ? 1 : 0,
  );
  // Appended, not joined: a join copies every nested member at each level.
  let members = "";
  for (const [key, entry] of entries) {
    const separator = members === "" ? "" : ",";
    members += `${separator}${JSON.stringify(key)}:${stableJson(entry)}`;
  }
  return `{${members}}`;
};

export const computeDeploymentManifestJsonDigest = (value: unknown): string => {
  const normalized = normalizeDeploymentManifestJsonValueInternal(
    value,
    "Deployment manifest JSON digest input",
    false,
  );
  return bytesToHex(sha256(new TextEncoder().encode(stableJson(normalized))));
};

const exactRoot = (candidate: Record<string, unknown>): void => {
  const expected = new Set<string>([
    ...DEPLOYMENT_MANIFEST_ROOT_KEYS,
    ...DEPLOYMENT_MANIFEST_OPTIONAL_ROOT_KEYS,
  ]);
  for (const key of Object.keys(candidate)) {
    if (!expected.has(key)) {
      throw new Error(`Deployment manifest value.${key} is unexpected`);
    }
  }
  for (const key of DEPLOYMENT_MANIFEST_ROOT_KEYS) {
    if (!Object.prototype.hasOwnProperty.call(candidate, key)) {
      throw new Error(`Deployment manifest value.${key} is required`);
    }
  }
};

/**
 * The deployment's identity: the hub-oracle minting policy id, 28 bytes as 56
 * lowercase hex. The manifest records it as `contracts.hubOracleMint.scriptHash`,
 * which finalized verification derives from that contract's script.
 */
export const deploymentManifestHubOraclePolicyId = (
  manifest: DeploymentManifest,
): string => {
  const hubOracleMint = manifest.contracts.hubOracleMint;
  if (hubOracleMint === undefined)
    throw new Error("deployment manifest has no contracts.hubOracleMint");
  return hubOracleMint.scriptHash;
};

/**
 * A named network's manifest must carry that network's static mapping; a
 * Custom network's is its genesis anchor, checked only for shape here.
 */
export const verifyDeploymentManifestL1SlotConfig = (
  network: unknown,
  value: unknown,
): void => {
  const config = parseL1SlotConfig(value, "Deployment manifest l1SlotConfig");
  if (network === "Mainnet" || network === "Preprod" || network === "Preview") {
    const expected = NAMED_NETWORK_L1_SLOT_CONFIGS[network];
    if (!l1SlotConfigsEqual(config, expected)) {
      throw new Error(
        `Deployment manifest l1SlotConfig must equal ${network}'s ${formatL1SlotConfig(expected)}, found ${formatL1SlotConfig(config)}`,
      );
    }
  }
};

export const verifyDeploymentManifestIdentity = (
  value: unknown,
  options: Readonly<{ profileBinding?: "selected" | "any-known" }> = {},
): Record<string, unknown> => {
  const candidate = requireRecord(value, "Deployment manifest value");
  if (candidate.schemaVersion !== MIDGARD_DEPLOYMENT_MANIFEST_SCHEMA_VERSION) {
    throw new Error(
      `Deployment manifest schemaVersion must be ${MIDGARD_DEPLOYMENT_MANIFEST_SCHEMA_VERSION}`,
    );
  }
  exactRoot(candidate);
  if (!isMidgardConsensusProfile(candidate.consensusProfile)) {
    throw new Error(
      "Deployment manifest consensusProfile must exactly match canonical V1",
    );
  }
  if (candidate.consensusProfileDigest !== MIDGARD_CONSENSUS_PROFILE_DIGEST) {
    throw new Error(
      "Deployment manifest consensusProfileDigest must exactly match canonical V1",
    );
  }
  const matchedProfile =
    options.profileBinding === "any-known"
      ? resolveKnownDeploymentProfileBinding(
          candidate.deploymentProfile,
          candidate.deploymentProfileDigest,
          candidate.network,
        )
      : (() => {
          verifyDeploymentProfileBinding(
            candidate.deploymentProfile,
            candidate.deploymentProfileDigest,
            candidate.network,
          );
          return SELECTED_DEPLOYMENT_PROFILE;
        })();
  const economics = parseDeploymentManifestEconomics(candidate.economics);
  if (stableJson(economics) !== stableJson(matchedProfile.economics)) {
    throw new Error(
      "Deployment manifest economics must match deployment profile",
    );
  }
  const daCandidate =
    typeof candidate.da === "object" &&
    candidate.da !== null &&
    !Array.isArray(candidate.da)
      ? (candidate.da as Record<string, unknown>)
      : null;
  if (daCandidate?.scheme === "celestia-v1") {
    if (candidate.availabilityChallenge !== null) {
      throw new Error(
        "Deployment manifest availabilityChallenge must be null for celestia-v1",
      );
    }
  } else {
    parseDeploymentManifestAvailabilityChallenge(
      candidate.availabilityChallenge,
      matchedProfile,
    );
  }
  verifyDeploymentManifestL1SlotConfig(
    candidate.network,
    candidate.l1SlotConfig,
  );
  if (Object.prototype.hasOwnProperty.call(candidate, "l1Origin")) {
    parseL1OriginRecord(candidate.l1Origin, "Deployment manifest l1Origin");
  }
  return candidate;
};
