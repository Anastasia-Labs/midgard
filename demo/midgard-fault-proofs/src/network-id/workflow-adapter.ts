/**
 * Resumable network-id workflow adapter for a current-head proof whose field-2
 * opening fits inline. Larger tiered openings remain fail-closed
 * because every publication/certificate needs its own workflow
 * action before the final proof transaction.
 */

export {
  admitNetworkIdAcceptedForcedArtifact,
  networkIdAcceptedForcedArtifactFromPrepared,
  type NetworkIdAcceptedForcedWorkflowArtifact,
} from "./workflow-adapter.accepted-forced-artifact.js";
export {
  admitNetworkIdForcedArtifact,
  admitNetworkIdWorkflowArtifact,
  type AdmittedNetworkIdArtifact,
  networkIdForcedArtifactFromPrepared,
  type NetworkIdRawL1ObservationPort,
} from "./workflow-adapter.admit-network-id-forced-artifact.js";
export {
  createManifestBoundNetworkIdWorkflow,
  runOrResumeManifestBoundNetworkIdWorkflow,
} from "./workflow-adapter.create-manifest-bound-network-id-workflow.js";
export {
  createNetworkIdAuthenticatedL1TerminalVerifier,
  createNetworkIdL1ObservationPort,
  createNetworkIdRawL1ObservationPort,
  type NetworkIdWorkflowAdapterConfig,
} from "./workflow-adapter.create-network-id-raw-l1-observation-port.js";
export { createNetworkIdWorkflowAdapter } from "./workflow-adapter.create-network-id-workflow-adapter.js";
export {
  networkIdOwnThreadPositions,
  withNetworkIdOwnThreadReclaim,
} from "./workflow-adapter.own-thread-reclaim.js";
export {
  NetworkIdForcedSourceSchema,
  type NetworkIdForcedWorkflowArtifact,
} from "./workflow-adapter.prepared-from-artifact.js";
export {
  type ManifestBoundNetworkIdRuntimeSeal,
  type ManifestBoundNetworkIdWorkflow,
  type ManifestBoundNetworkIdWorkflowConfig,
  sealManifestBoundNetworkIdRuntime,
} from "./workflow-adapter.seal-manifest-bound-network-id-runtime.js";
