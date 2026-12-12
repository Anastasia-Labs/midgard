import { isAbsolute, normalize } from "node:path";

import {
  type DeploymentManifestAvailabilityChallenge,
  parseDeploymentManifestAvailabilityChallenge,
  verifyFinalizedDeploymentManifest,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import { type L1Origin } from "@al-ft/midgard-core/l1-origin";

import {
  type CommitteeConfig,
  type Env,
  type LocalStateConfig,
  type NativeLedgerConfig,
} from "./config.committee-config.js";
import { optionalNonEmpty } from "./config.operational-provider-identity.js";

export const nonNegativeInt = (value: string, name: string): number => {
  const parsed = Number(value);
  if (!Number.isSafeInteger(parsed) || parsed < 0) {
    throw new Error(`${name} must be a non-negative integer`);
  }
  return parsed;
};

export const positiveInt = (value: string, name: string): number => {
  const parsed = Number(value);
  if (!Number.isSafeInteger(parsed) || parsed <= 0) {
    throw new Error(`${name} must be a positive integer`);
  }
  return parsed;
};

export const signerIndex = (value: string): number => {
  const parsed = nonNegativeInt(value, "DA_SIGNER_INDEX");
  if (parsed > 255) {
    throw new Error("DA_SIGNER_INDEX must fit in one byte");
  }
  return parsed;
};

export const optionalSignerConfig = (
  env: Env,
): Pick<CommitteeConfig, "signerIndex" | "signerKeySource"> => {
  const index = optionalNonEmpty(env.DA_SIGNER_INDEX);
  const indexedSources = Object.keys(env).filter((name) =>
    name.startsWith("DA_SIGNER_KEY_SOURCE_"),
  );
  if (indexedSources.length > 0) {
    if (env.DA_SIGNER_KEY_SOURCE !== undefined) {
      throw new Error(
        "Use either DA_SIGNER_KEY_SOURCE or indexed DA_SIGNER_KEY_SOURCE_<index> settings, not both",
      );
    }
    for (const name of indexedSources) {
      const suffix = name.slice("DA_SIGNER_KEY_SOURCE_".length);
      if (
        !/^(0|[1-9][0-9]{0,2})$/u.test(suffix) ||
        Number(suffix) > 255 ||
        optionalNonEmpty(env[name]) === undefined
      ) {
        throw new Error(
          "Indexed DA signer sources require canonical indices from 0 to 255 and nonempty values",
        );
      }
    }
    if (index === undefined) {
      throw new Error(
        "DA_SIGNER_INDEX is required to select an indexed signer",
      );
    }
    const selectedIndex = signerIndex(index);
    const selectedSource = optionalNonEmpty(
      env[`DA_SIGNER_KEY_SOURCE_${selectedIndex}`],
    );
    if (selectedSource === undefined) {
      throw new Error("No indexed DA signer source matches DA_SIGNER_INDEX");
    }
    return { signerIndex: selectedIndex, signerKeySource: selectedSource };
  }
  const keySource = optionalNonEmpty(env.DA_SIGNER_KEY_SOURCE);
  if (index === undefined && keySource === undefined) {
    return {};
  }
  if (index === undefined || keySource === undefined) {
    throw new Error(
      "DA_SIGNER_INDEX and DA_SIGNER_KEY_SOURCE must be set together",
    );
  }
  return {
    signerIndex: signerIndex(index),
    signerKeySource: keySource,
  };
};

export const localState = (env: Env): LocalStateConfig => {
  const databaseUrl = optionalNonEmpty(env.DA_COMMITTEE_DATABASE_URL);
  if (databaseUrl === undefined) {
    throw new Error("DA_COMMITTEE_DATABASE_URL is required");
  }
  return { kind: "database", url: databaseUrl };
};

export const availabilityJournalPath = (env: Env): string | undefined => {
  const path = optionalNonEmpty(env.DA_AVAILABILITY_JOURNAL_PATH);
  if (path !== undefined && !isAbsolute(path)) {
    throw new Error(
      "DA_AVAILABILITY_JOURNAL_PATH must be an absolute durable file path",
    );
  }
  return path;
};

const NATIVE_LEDGER_PATH_SETTINGS = [
  ["socketPath", "L1_NODE_SOCKET_PATH"],
  ["nodeConfigPath", "L1_NODE_CONFIG_PATH"],
  ["binaryPath", "L1_NODE_TRANSPORT_BINARY_PATH"],
] as const;

export const DEFAULT_NATIVE_LEDGER_AUTHORITY_ID = "local-cardano-node";

export const NATIVE_LEDGER_AUTHORITY_ID =
  /^[a-z0-9](?:[a-z0-9._-]{0,62}[a-z0-9])?$/u;

/**
 * The local node settings are all-or-none: the committee's L1 follower reads
 * and submits through this node, and reward-account reads use its ledger.
 * Paths must be lexically canonical here; symlinks are refused when the
 * authority is resolved against the filesystem.
 */
export const parseNativeLedgerConfig = (
  env: Env,
): NativeLedgerConfig | undefined => {
  const values = NATIVE_LEDGER_PATH_SETTINGS.map(
    ([field, name]) => [field, name, optionalNonEmpty(env[name])] as const,
  );
  const missing = values.filter(([, , value]) => value === undefined);
  if (missing.length === values.length) {
    return undefined;
  }
  if (missing.length > 0) {
    throw new Error(
      `Local node ledger settings are all-or-none; missing ${missing.map(([, name]) => name).join(", ")}`,
    );
  }
  for (const [, name, value] of values) {
    if (
      !isAbsolute(value!) ||
      normalize(value!) !== value ||
      (value !== "/" && value!.endsWith("/"))
    ) {
      throw new Error(`${name} must be an absolute canonical path`);
    }
  }
  const authorityNodeId =
    optionalNonEmpty(env.CARDANO_LOCAL_NODE_AUTHORITY_ID) ??
    DEFAULT_NATIVE_LEDGER_AUTHORITY_ID;
  if (!NATIVE_LEDGER_AUTHORITY_ID.test(authorityNodeId)) {
    throw new Error(
      "CARDANO_LOCAL_NODE_AUTHORITY_ID must be a native ledger authority id (lowercase letters, digits, '.', '_' or '-', at most 64 characters, alphanumeric at both ends) when the local node ledger is configured",
    );
  }
  const [socketPath, nodeConfigPath, binaryPath] = values.map(
    ([, , value]) => value!,
  );
  return {
    authorityNodeId,
    socketPath: socketPath!,
    nodeConfigPath: nodeConfigPath!,
    binaryPath: binaryPath!,
  };
};

export const contractDeploymentManifestConfig = (
  contractDeploymentInfo: Record<string, unknown>,
): {
  readonly network: string;
  readonly daRetentionDays: number;
  readonly finalityDepth: number;
  readonly automaticRecoveryMaxDepth: number;
  readonly availabilityChallenge: DeploymentManifestAvailabilityChallenge;
  readonly l1Origin?: L1Origin;
} => {
  const verified = verifyFinalizedDeploymentManifest(contractDeploymentInfo);
  if (verified.da.scheme !== "committee-v1") {
    throw new Error(
      `da-committee-node requires a committee-v1 deployment manifest, received ${verified.da.scheme}`,
    );
  }
  return {
    network: verified.network,
    // The retention window is part of the verified deployment identity.
    daRetentionDays: verified.da.transportProfile.retentionDays,
    finalityDepth: verified.l1Finality.confirmationDepth,
    automaticRecoveryMaxDepth: verified.l1Finality.automaticRecoveryMaxDepth,
    // Preserve the parser's independently owned, frozen configuration value.
    availabilityChallenge: parseDeploymentManifestAvailabilityChallenge(
      verified.availabilityChallenge,
    ),
    ...(verified.l1Origin === undefined ? {} : { l1Origin: verified.l1Origin }),
  };
};
