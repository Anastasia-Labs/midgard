import {
  daBondManifestAmounts,
  requireSelectedDeploymentProfile,
  SELECTED_DEPLOYMENT_PROFILE,
} from "@al-ft/midgard-core/deployment-profile";

/**
 * Plain `process.env` readers for code that runs outside a `NodeConfig`
 * layer. Every function validates on each call and caches nothing.
 */

/** `undefined` for unset *and* for present-but-blank, which callers all treat alike. */
export const trimmedEnvironmentValue = (name: string): string | undefined => {
  const raw = process.env[name]?.trim();
  return raw === undefined || raw.length === 0 ? undefined : raw;
};

/**
 * A positive decimal integer that must be spelled explicitly — no default, no
 * leading zero, no sign, and inside the safe-integer range.
 */
export const requiredPositiveIntegerEnvironmentValue = (
  name: string,
): number => {
  const raw = process.env[name]?.trim();
  if (raw === undefined || !/^[1-9][0-9]*$/u.test(raw)) {
    throw new Error(`${name} must be an explicit positive decimal integer`);
  }
  const parsed = Number(raw);
  if (!Number.isSafeInteger(parsed)) {
    throw new Error(`${name} must fit a JavaScript safe integer`);
  }
  return parsed;
};

const DA_AVAILABILITY_RESPONSE_CLASSES = {
  smallPayloadMaxBytes: 65_536,
  smallResponseWindowMs:
    SELECTED_DEPLOYMENT_PROFILE.timing.da_small_response_window_ms,
  fullPayloadMaxBytes: 67_108_864,
  fullResponseWindowMs:
    SELECTED_DEPLOYMENT_PROFILE.timing.da_full_response_window_ms,
} as const;

/**
 * The nine `MIDGARD_DA_AVAILABILITY_*` variables, parsed into the shape
 * `parseDeploymentManifestAvailabilityChallenge` accepts, with the pooled DA
 * bond amounts taken from the selected deployment profile: the manifest parser
 * refuses any other value, so they are not configurable.
 *
 * Returned unparsed so each caller keeps its own downstream conversion — one
 * builds `SDK.DaAvailabilityParameters`, the other a manifest section — while
 * the environment reading and validation happen once.
 */
export const daAvailabilityChallengeEnvironmentInput = () => {
  const integer = requiredPositiveIntegerEnvironmentValue;
  return {
    responseClasses: DA_AVAILABILITY_RESPONSE_CLASSES,
    responseGeometry: {
      chunkByteLength: integer("MIDGARD_DA_AVAILABILITY_CHUNK_BYTE_LENGTH"),
      trancheByteLength: integer("MIDGARD_DA_AVAILABILITY_TRANCHE_BYTE_LENGTH"),
      maxTrancheCount: integer("MIDGARD_DA_AVAILABILITY_MAX_TRANCHE_COUNT"),
    },
    ...daBondManifestAmounts(),
    challengerBondLovelace: integer(
      "MIDGARD_DA_AVAILABILITY_CHALLENGER_BOND_LOVELACE",
    ),
    maxOpenFeeLovelace: integer(
      "MIDGARD_DA_AVAILABILITY_MAX_OPEN_FEE_LOVELACE",
    ),
    maxPublicationFeeLovelace: integer(
      "MIDGARD_DA_AVAILABILITY_MAX_PUBLICATION_FEE_LOVELACE",
    ),
    maxSettlementFeeLovelace: integer(
      "MIDGARD_DA_AVAILABILITY_MAX_SETTLEMENT_FEE_LOVELACE",
    ),
    maxCloseFeeLovelace: integer(
      "MIDGARD_DA_AVAILABILITY_MAX_CLOSE_FEE_LOVELACE",
    ),
    maxTimeoutFeeLovelace: integer(
      "MIDGARD_DA_AVAILABILITY_MAX_TIMEOUT_FEE_LOVELACE",
    ),
  };
};

export const deploymentEconomicsFromEnvironment = () =>
  requireSelectedDeploymentProfile(
    process.env.MIDGARD_DEPLOYMENT_PROFILE?.trim(),
  ).economics;

/**
 * The validation-trace dispute bond in lovelace for `celestia-v1` deployments
 * (which omit `MIDGARD_DA_AVAILABILITY_*`).
 */
export const disputeBondLovelaceFromEnvironment = (): bigint =>
  BigInt(
    requiredPositiveIntegerEnvironmentValue("MIDGARD_DISPUTE_BOND_LOVELACE"),
  );

/**
 * Override for the deployment manifest written by `contract-deployment-info`.
 * Three readers, three different fallbacks — the default output path, a hard
 * failure, and "no manifest configured" — so this returns the override only.
 */
export const contractDeploymentInfoPathOverride = (): string | undefined =>
  trimmedEnvironmentValue("MIDGARD_CONTRACT_DEPLOYMENT_INFO_PATH");

/**
 * Override for the Plutarch blueprint. Both readers fall back to their own
 * candidate list, which legitimately differs by module depth, so only the
 * override is shared.
 */
export const realBlueprintPathOverride = (): string | undefined =>
  trimmedEnvironmentValue("MIDGARD_REAL_BLUEPRINT_PATH");
