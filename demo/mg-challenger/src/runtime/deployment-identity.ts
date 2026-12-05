export {
  WATCHER_DEPLOYMENT_AVAILABILITY_CHALLENGE_AUTHORITY_SCHEMA_VERSION,
  WATCHER_DEPLOYMENT_IDENTITY_SIGNATURE_DOMAIN,
  WATCHER_DEPLOYMENT_PROTOCOL_SCRIPT_AUTHORITY_SCHEMA_VERSION,
  WATCHER_DEPLOYMENT_RELEASE_BINDINGS_SCHEMA_VERSION,
  WATCHER_SIGNED_DEPLOYMENT_IDENTITY_SCHEMA_VERSION,
  WatcherDeploymentIdentityError,
  type WatcherDeploymentIdentityErrorCode,
  type WatcherDeploymentIdentityPolicy,
  type WatcherDeploymentTrustRoot,
  type WatcherFraudProofCatalogueIdentity,
  type WatcherReferenceScriptIdentity,
} from "./deployment-identity.catalogue-category-to-contract.js";
export { makeWatcherDeploymentIdentitySignaturePayload } from "./deployment-identity.parse-policy.js";
export {
  type VerifiedWatcherDeploymentIdentity,
  type WatcherDeploymentAvailabilityChallengeAuthority,
  type WatcherDeploymentProtocolScriptAuthority,
} from "./deployment-identity.parse-trust-roots.js";
export { verifyWatcherDeploymentIdentity } from "./deployment-identity.verify-watcher-deployment-identity.js";
export {
  assertVerifiedWatcherDeploymentIdentity,
  readWatcherUserEventScriptBinding,
  verifyWatcherUserEventScriptBinding,
  watcherDeploymentProtocolScriptAuthority,
  type WatcherUserEventScriptBinding,
} from "./deployment-identity.verify-watcher-user-event-script-binding.js";
export {
  matchesWatcherSignedDeploymentManifest,
  watcherDeploymentAppliedScriptHashes,
  watcherDeploymentAvailabilityChallengeAuthority,
  watcherDeploymentAvailabilityChallengeAuthorityOptional,
  watcherDeploymentDaConfig,
  watcherDeploymentReleaseEconomicsAuthority,
  watcherDeploymentReleaseFinalityAuthority,
  watcherDeploymentReleaseFinalityPolicy,
} from "./deployment-identity.watcher-deployment-availability-challenge-authority.js";
