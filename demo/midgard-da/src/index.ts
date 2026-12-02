export {
  CelestiaDaBackend,
  type CelestiaDaBackendConfig,
  DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES,
  DEFAULT_CELESTIA_RPC_TIMEOUT_MS,
  HttpCelestiaRpcAdapter,
  type HttpCelestiaRpcConfig,
} from "./adapters/celestia.js";
export {
  CommitteeDaBackend,
  type CommitteeDaBackendConfig,
} from "./adapters/committee.js";
export {
  InMemoryDaBackend,
  type InMemoryDaBackendConfig,
} from "./adapters/in-memory.js";
export {
  CELESTIA_DA_COMMITMENT_BYTES,
  CELESTIA_NAMESPACE_SIZE,
  CELESTIA_NAMESPACE_V0_PREFIX_ZEROS,
  CELESTIA_NAMESPACE_V0_USER_BYTES,
  CELESTIA_SHARE_SIZE,
  CELESTIA_SIGNER_SIZE,
  CELESTIA_SUBTREE_ROOT_THRESHOLD,
  decodeCelestiaDaCommitment,
  encodeCelestiaDaCommitment,
  shareCommitment,
  shareCommitmentV0,
  sharesForBlob,
  subtreeWidth,
  userNamespaceV0,
  validateUserNamespace,
} from "./engine/celestia-commitment.js";
export {
  buildCommitteeCommitment,
  committeeAttestationMessage,
  committeeCommitmentHash,
  committeePublishedTerminalCommitment,
  encodeCelestiaDaVerifierRedeemerHex,
  encodeCommitteeCommitmentCbor,
  encodeCommitteeDaVerifierRedeemerHex,
  verifyAndPackCommitteeWitnesses,
  verifyCommitteePayloadBinding,
} from "./engine/committee-commitment.js";
export {
  extractEmbeddedHeaderHash,
  maxPayloadInnerBytesForEnvelopeLimit,
  normalizeHeaderHash,
  type VerifiedEnvelope,
  verifyCandidateEnvelope,
} from "./engine/envelope.js";
export {
  asAbortError,
  type DaAttemptRecord,
  DaError,
  type DaErrorCode,
  type DaErrorOptions,
  isDaError,
} from "./errors.js";
export type {
  CelestiaGetBlobRequest,
  CelestiaGetBlobResponse,
  CelestiaRpcPort,
  CelestiaSubmitBlobRequest,
  CommitteeCommitL1Context,
  CommitteeL1ReadPort,
  CommitteeLibp2pPort,
  CommitteePeerDescriptor,
  CommitteeSubmitPayloadRequest,
  CommitteeSubmitPayloadResult,
} from "./ports.js";
export { createDaReadSnapshot } from "./snapshot.js";
export type {
  AvailabilityChallengeCapability,
  DaAvailabilityCommitmentData,
  DaBlockRef,
  DaChallengeStatus,
  DaCommitProof,
  DaCommitTxLayout,
  DaFetchOptions,
  DaOutRef,
  DaPreflightReport,
  DaPublisher,
  DaPublishInput,
  DaPublishOptions,
  DaReader,
  DaReadSnapshot,
  DaResponseGeometry,
  DaScheme,
  DaTrancheDescriptorData,
  VerifiedDaBlock,
} from "./types.js";

import {
  CelestiaDaBackend,
  type CelestiaDaBackendConfig,
} from "./adapters/celestia.js";
import {
  CommitteeDaBackend,
  type CommitteeDaBackendConfig,
} from "./adapters/committee.js";
import {
  InMemoryDaBackend,
  type InMemoryDaBackendConfig,
} from "./adapters/in-memory.js";
import type { DaPublisher, DaReader } from "./types.js";

export type DaBackendFactoryConfig =
  | ({ readonly kind: "committee-v1" } & CommitteeDaBackendConfig)
  | ({ readonly kind: "celestia-v1" } & CelestiaDaBackendConfig)
  | ({ readonly kind: "in-memory" } & InMemoryDaBackendConfig);

/** Construct a `DaPublisher` for the selected deployment backend. */
export const createDaPublisher = (
  config: DaBackendFactoryConfig,
): DaPublisher => {
  switch (config.kind) {
    case "committee-v1":
      return new CommitteeDaBackend(config);
    case "celestia-v1":
      return new CelestiaDaBackend(config);
    case "in-memory":
      return new InMemoryDaBackend(config);
  }
};

/** Construct a keyless `DaReader` for the selected deployment backend. */
export const createDaReader = (config: DaBackendFactoryConfig): DaReader =>
  createDaPublisher(config);
