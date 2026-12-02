import {
  computeDeploymentManifestJsonDigest,
  type DeploymentManifestDa,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import type { FraudProofReleaseEconomicsAuthority } from "@al-ft/midgard-fault-proofs/workflow/release-economics-policy";
import type {
  FraudProofReleaseFinalityAuthority,
  VerifiedFraudProofReleaseFinalityPolicy,
} from "@al-ft/midgard-fault-proofs/workflow/release-finality-policy";

import { fail } from "./deployment-identity.catalogue-category-to-contract.js";
import {
  appliedScriptHashesByDeploymentIdentity,
  availabilityChallengeAuthorityByDeploymentIdentity,
  releaseEconomicsAuthorityByDeploymentIdentity,
  releaseFinalityAuthorityByDeploymentIdentity,
  releaseFinalityByDeploymentIdentity,
  signedManifestByDeploymentIdentity,
  type VerifiedWatcherDeploymentIdentity,
  type WatcherDeploymentAvailabilityChallengeAuthority,
} from "./deployment-identity.parse-trust-roots.js";
import { assertVerifiedWatcherDeploymentIdentity } from "./deployment-identity.verify-watcher-user-event-script-binding.js";

/** Exact applied scripts from the already verified deployment manifest. */
export const watcherDeploymentAppliedScriptHashes = (
  identity: VerifiedWatcherDeploymentIdentity,
): Readonly<Record<string, string>> => {
  assertVerifiedWatcherDeploymentIdentity(identity);
  return (
    appliedScriptHashesByDeploymentIdentity.get(identity) ??
    fail("invalid_field", "$.verifiedDeploymentIdentity.appliedScriptHashes")
  );
};

/**
 * Returns the exact availability geometry, bonds, owner, response classes and every
 * lifecycle fee ceiling admitted by the signed deployment manifest. A plain
 * object with the same fields is not production authority.
 */
export const watcherDeploymentAvailabilityChallengeAuthority = (
  identity: VerifiedWatcherDeploymentIdentity,
): WatcherDeploymentAvailabilityChallengeAuthority => {
  assertVerifiedWatcherDeploymentIdentity(identity);
  return (
    availabilityChallengeAuthorityByDeploymentIdentity.get(identity) ??
    fail("invalid_field", "$.verifiedDeploymentIdentity.availabilityChallenge")
  );
};

/** Optional variant for deployments whose DA backend disables interactive availability challenges (e.g. `celestia-v1`). */
export const watcherDeploymentAvailabilityChallengeAuthorityOptional = (
  identity: VerifiedWatcherDeploymentIdentity,
): WatcherDeploymentAvailabilityChallengeAuthority | undefined => {
  assertVerifiedWatcherDeploymentIdentity(identity);
  return availabilityChallengeAuthorityByDeploymentIdentity.get(identity);
};

/** Returns the verified signed manifest's DA backend specification (`committee-v1` or `celestia-v1`). */
export const watcherDeploymentDaConfig = (
  identity: VerifiedWatcherDeploymentIdentity,
): DeploymentManifestDa => {
  assertVerifiedWatcherDeploymentIdentity(identity);
  const signed =
    signedManifestByDeploymentIdentity.get(identity) ??
    fail("invalid_field", "$.verifiedDeploymentIdentity.manifest");
  return signed.da;
};

/**
 * Returns the release-finality authority minted by the signed deployment
 * verifier. The authority method authenticates its receiver, so spreading or
 * structurally copying the object cannot preserve workflow authority.
 */
export const watcherDeploymentReleaseFinalityAuthority = (
  identity: VerifiedWatcherDeploymentIdentity,
): FraudProofReleaseFinalityAuthority => {
  assertVerifiedWatcherDeploymentIdentity(identity);
  return (
    releaseFinalityAuthorityByDeploymentIdentity.get(identity) ??
    fail("invalid_field", "$.verifiedDeploymentIdentity.releaseFinality")
  );
};

/**
 * Returns the release-finality policy the signed deployment verifier admitted,
 * for synchronous consumers that bind L1 sources and runtime configuration to
 * the deployment's confirmation depth.
 */
export const watcherDeploymentReleaseFinalityPolicy = (
  identity: VerifiedWatcherDeploymentIdentity,
): VerifiedFraudProofReleaseFinalityPolicy => {
  assertVerifiedWatcherDeploymentIdentity(identity);
  return (
    releaseFinalityByDeploymentIdentity.get(identity) ??
    fail("invalid_field", "$.verifiedDeploymentIdentity.releaseFinality")
  );
};

/**
 * Returns the exact release-economics authority minted by signed deployment
 * verification. Structural copies cannot select a different collateral floor
 * or other release economics amount after launch.
 */
export const watcherDeploymentReleaseEconomicsAuthority = (
  identity: VerifiedWatcherDeploymentIdentity,
): FraudProofReleaseEconomicsAuthority => {
  assertVerifiedWatcherDeploymentIdentity(identity);
  return (
    releaseEconomicsAuthorityByDeploymentIdentity.get(identity) ??
    fail("invalid_field", "$.verifiedDeploymentIdentity.releaseEconomics")
  );
};

/**
 * Whether a manifest read from another source (a file, a saved release) has
 * exactly the content the release signature covers.
 */
export const matchesWatcherSignedDeploymentManifest = (
  identity: VerifiedWatcherDeploymentIdentity,
  manifest: unknown,
): boolean => {
  assertVerifiedWatcherDeploymentIdentity(identity);
  const signed =
    signedManifestByDeploymentIdentity.get(identity) ??
    fail("invalid_field", "$.verifiedDeploymentIdentity.manifest");
  return (
    computeDeploymentManifestJsonDigest(manifest) ===
    computeDeploymentManifestJsonDigest(signed)
  );
};
