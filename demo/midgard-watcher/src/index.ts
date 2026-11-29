export {
  authenticWatcherDaBondPool,
  deriveWatcherDaBondPoolObservation,
  type WatcherDaBondPoolObservation,
} from "./availability/pool-observation.js";
export { createWatcherFaultDecisionBridge } from "./fault-proofs/fault-decision-bridge.create-watcher-fault-decision-bridge.js";
export {
  WATCHER_FAULT_DECISION_BRIDGE_SCHEMA_VERSION,
  type WatcherFaultDecisionBridge,
  type WatcherFaultDecisionBridgeResult,
  type WatcherFaultDecisionTarget,
} from "./fault-proofs/fault-decision-bridge.selected-target.js";
export {
  openWatcherFaultDecisionJournal,
  readWatcherFaultDecisionEvidence,
} from "./fault-proofs/fault-decision-journal.create-journal.js";
export {
  WATCHER_FAULT_DECISION_JOURNAL_SCHEMA_VERSION,
  WATCHER_FAULT_DECISION_RECORD_SCHEMA_VERSION,
  type WatcherFaultDecisionJournal,
  type WatcherPersistedFaultDecisionRecord,
} from "./fault-proofs/fault-decision-journal.exact-record.js";
export {
  createWatcherFaultProofApplication,
  createWatcherFaultProofReadinessApplication,
} from "./fault-proofs/fault-proof-application.create-watcher-fault-proof-readiness-application.js";
export {
  WATCHER_FAULT_PROOF_APPLICATION,
  WATCHER_FAULT_PROOF_STARTUP_READINESS,
  WATCHER_INSTALLED_WORKFLOW_CATEGORIES,
  WATCHER_MISSING_WORKFLOW_CATEGORIES,
  WATCHER_STARTUP_READINESS_HEADER_HASH,
  type WatcherFaultProofApplication,
  type WatcherFaultProofApplicationDependencies,
  type WatcherFaultProofApplicationOptions,
  type WatcherFaultProofHeaderClassificationInput,
  type WatcherFaultProofInfrastructureAuthority,
  type WatcherFaultProofStartupReadiness,
  type WatcherInstalledWorkflowCategory,
} from "./fault-proofs/fault-proof-application.production-dependencies.js";
export type { WatcherFaultProofProgressRequest } from "./fault-proofs/fault-proof-progress-authority.types.js";
export { createWatcherFaultProofSupervisor } from "./fault-proofs/fault-proof-supervisor.create-watcher-fault-proof-supervisor.js";
export {
  WATCHER_FAULT_PROOF_SUPERVISOR_SCHEMA_VERSION,
  type WatcherFaultProofDeadline,
  watcherFaultProofDeadline,
  type WatcherFaultProofJob,
  type WatcherFaultProofSupervisor,
  type WatcherFaultProofSupervisorStatus,
} from "./fault-proofs/fault-proof-supervisor.validate-job.js";
export {
  assertWatcherWorkflowFundingProfileOverlay,
  createWatcherWorkflowFundingProfileBundle,
  loadWatcherWorkflowFundingProfileOverlay,
  WATCHER_WORKFLOW_FUNDING_CONFIGURATION,
  WATCHER_WORKFLOW_FUNDING_PROFILE_BUNDLE,
  WATCHER_WORKFLOW_FUNDING_PROFILE_OVERLAY,
  type WatcherWorkflowFundingProfileBody,
  type WatcherWorkflowFundingProfileBundle,
  type WatcherWorkflowFundingProfileOverlay,
  workflowFundingProfileFromOverlay,
} from "./funding/workflow-funding-profile-overlay.js";
export {
  assertWatcherStateQueueObservation,
  type WatcherAuthenticatedStateQueueObservation,
  type WatcherCorrectionLockObservation,
  type WatcherStateQueueHeaderObservation,
} from "./indexers/authenticated-state-queue-observation.parse-persisted-header.js";
export {
  deriveWatcherNativeGenesisIdentity,
  type WatcherNativeNodeConfig,
} from "./l1/native-chain-sync.derive-watcher-native-genesis-identity.js";
export {
  retryWatcherL1Transient,
  WatcherL1UnavailableError,
} from "./l1/transient-retry.js";
export {
  openWatcherDeploymentFollower,
  type WatcherDeploymentFollower,
  watcherFollowedScripts,
} from "./l1-follower/deployment-follower.js";
export { isPublicDaPeerHostname } from "./runtime/config.parse-providers.js";
export { parseWatcherConfig } from "./runtime/config.parse-watcher-config.js";
export {
  parseWatcherConfigJson,
  parseWatcherStrictJsonValue,
} from "./runtime/config.strict-json-reader.js";
export {
  WATCHER_CONFIG_BOUNDS,
  WATCHER_CONFIG_SCHEMA_VERSION,
  type WatcherConfig,
  WatcherConfigError,
  type WatcherConfigErrorCode,
  type WatcherConfigMode,
  type WatcherDaPeerConfig,
  type WatcherL1Config,
  type WatcherL1SourceConfig,
  type WatcherRollbackAuthorityKeySource,
  type WatcherTargetNetwork,
  type WatcherWalletKeySource,
} from "./runtime/config.watcher-config.js";
export {
  assertWatcherVerifiedDeploymentAuthority,
  loadWatcherVerifiedDeploymentAuthority,
  type VerifiedWatcherDeploymentAuthority,
} from "./runtime/deployment-authority.js";
export {
  WATCHER_DEPLOYMENT_PROTOCOL_SCRIPT_AUTHORITY_SCHEMA_VERSION,
  WatcherDeploymentIdentityError,
  type WatcherDeploymentIdentityErrorCode,
  type WatcherDeploymentIdentityPolicy,
  type WatcherDeploymentTrustRoot,
  type WatcherFraudProofCatalogueIdentity,
  type WatcherReferenceScriptIdentity,
} from "./runtime/deployment-identity.catalogue-category-to-contract.js";
export { makeWatcherDeploymentIdentitySignaturePayload } from "./runtime/deployment-identity.parse-policy.js";
export type {
  VerifiedWatcherDeploymentIdentity,
  WatcherDeploymentProtocolScriptAuthority,
} from "./runtime/deployment-identity.parse-trust-roots.js";
export { verifyWatcherDeploymentIdentity } from "./runtime/deployment-identity.verify-watcher-deployment-identity.js";
export { watcherDeploymentProtocolScriptAuthority } from "./runtime/deployment-identity.verify-watcher-user-event-script-binding.js";
export {
  matchesWatcherSignedDeploymentManifest,
  watcherDeploymentAppliedScriptHashes,
  watcherDeploymentAvailabilityChallengeAuthority,
  watcherDeploymentReleaseEconomicsAuthority,
  watcherDeploymentReleaseFinalityAuthority,
  watcherDeploymentReleaseFinalityPolicy,
} from "./runtime/deployment-identity.watcher-deployment-availability-challenge-authority.js";
export {
  authorWatcherDeploymentRelease,
  type WatcherDeploymentReleasePaths,
  type WatcherDeploymentReleaseWriter,
  type WatcherExistingAuthorityPolicy,
} from "./runtime/deployment-release-authoring.js";
export {
  startWatcherOperationsHttpServer,
  WATCHER_OPERATIONS_HTTP,
  type WatcherOperationsHttpServer,
} from "./runtime/operations-http.js";
export {
  createWatcherOperationsObservability,
  WATCHER_ALERT_CODES,
  WATCHER_INFORMATIONAL_ALERT_CODES,
  WATCHER_OPERATIONS_OBSERVABILITY,
  WATCHER_PROOF_STAGE_KINDS,
  type WatcherAlertCode,
  type WatcherAlertDiagnostic,
  type WatcherDaFetchDiagnostic,
  type WatcherEventDiagnostic,
  type WatcherL1SourceDiagnostic,
  type WatcherOperationsApi,
  type WatcherOperationsDaBondPool,
  type WatcherOperationsDaBondPoolReadFailure,
  type WatcherOperationsDiagnostic,
  type WatcherOperationsDiagnosticKind,
  type WatcherOperationsMetrics,
  type WatcherOperationsObservability,
  type WatcherOperationsPage,
  type WatcherOperationsSink,
  type WatcherOperationsStatus,
  type WatcherProofStageKind,
  type WatcherProofStepDiagnostic,
  type WatcherVerificationDiagnostic,
} from "./runtime/operations-observability.js";
export { WATCHER_PACKAGE_NAME } from "./runtime/package-name.js";
export {
  decodeWatcherAuthenticationKey32,
  loadWatcherProcessConfigFile,
  loadWatcherSecretText,
  parseWatcherProcessConfig,
  WATCHER_PROCESS_CONFIG_SCHEMA_VERSION,
  type WatcherProcessConfig,
  watcherSecretSourceIdentity,
} from "./runtime/process-config.js";
export {
  runWatcherCommand,
  WATCHER_COMMAND_FAILURE_EXIT_CODE,
  type WatcherCommand,
  type WatcherCommandIo,
} from "./runtime/scaffold.js";
export { WATCHER_STARTUP_L1_BUDGET_MS } from "./runtime/startup-progress.js";
export {
  createWatcherDecisionDriver,
  type WatcherDecisionDriver,
} from "./runtime/watcher-runtime.decision-driver.js";
export {
  WATCHER_DECISION_PASS_FAILED,
  WATCHER_RELEASE_OBSERVATION_PENDING,
  type WatcherDecisionReadiness,
} from "./runtime/watcher-runtime.decision-readiness.js";
export {
  WATCHER_RUNTIME_SCHEMA_VERSION,
  type WatcherRuntime,
} from "./runtime/watcher-runtime.launch-checks.js";
export { createWatcherRuntime } from "./runtime/watcher-runtime.startup-hold.js";
export {
  watcherCanonicalJson,
  WatcherDurableStoreError,
  type WatcherDurableStoreErrorCode,
} from "./storage/durable-store.canonical-json.js";
export type {
  WatcherPublicDaLibp2pTransportV1,
  WatcherPublicDaRequest,
} from "./storage/public-da-client.js";
export {
  createWatcherPublicDaLibp2pTransport,
  encodeWatcherPublicDaFrame,
  readWatcherPublicDaFrames,
  type WatcherPublicDaLibp2pFactory,
  WatcherPublicDaLibp2pTransport,
  type WatcherPublicDaLibp2pTransportOptions,
} from "./storage/public-da-libp2p-transport.js";
export {
  createWatcherRetainedDaRuntime,
  createWatcherRetainedDaRuntimeOwner,
  createWatcherWorkflowRuntimeLoader,
  type WatcherWorkflowInfrastructure,
  type WatcherWorkflowInfrastructureBuilder,
} from "./storage/retained-da-runtime.create-watcher-retained-da-runtime-owner.js";
export {
  WATCHER_RETAINED_DA_RUNTIME,
  type WatcherRetainedDaRuntime,
  type WatcherRetainedDaRuntimeOptions,
  type WatcherRetainedDaRuntimeOwner,
  type WatcherRetainedDaTransportStatus,
} from "./storage/retained-da-runtime.retained-da-request-permits.js";
export {
  type LoadedWatcherRuleBundle,
  WATCHER_RULE_BUNDLE_REJECTION_SELECTION,
  WATCHER_RULE_BUNDLE_SCHEMA_VERSION,
  WATCHER_RULE_BUNDLE_TRANSITION_PRIORITY,
  WATCHER_RULE_BUNDLE_VALIDATION_PHASE_PRIORITY,
  WATCHER_RULE_BUNDLE_VERSION,
  type WatcherRuleBundle,
  type WatcherRuleBundleConstructionIdentity,
  WatcherRuleBundleError,
  type WatcherRuleBundleErrorCode,
  type WatcherRuleBundleFeature,
  type WatcherRuleBundleTargetParameters,
} from "./verification/rule-bundle.canonical-json-value.js";
export {
  computeWatcherRuleBundleCommitment,
  loadWatcherRuleBundle,
  makeWatcherCanonicalRuleBundle,
  parseWatcherRuleBundle,
} from "./verification/rule-bundle.parse-watcher-rule-bundle.js";
export {
  DEPLOYMENT_RELEASE_SIGNATURE_DOMAIN as WATCHER_DEPLOYMENT_IDENTITY_SIGNATURE_DOMAIN,
  DEPLOYMENT_RELEASE_BINDINGS_SCHEMA_VERSION as WATCHER_DEPLOYMENT_RELEASE_BINDINGS_SCHEMA_VERSION,
  SIGNED_DEPLOYMENT_RELEASE_SCHEMA_VERSION as WATCHER_SIGNED_DEPLOYMENT_IDENTITY_SCHEMA_VERSION,
} from "@al-ft/midgard-core/deployment-release";
