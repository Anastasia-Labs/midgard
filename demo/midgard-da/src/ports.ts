import type {
  DaAvailabilityCommitmentData,
  DaBlockRef,
  DaOutRef,
} from "./types.js";

/** One committee peer addressable by `CommitteeLibp2pPort`. */
export type CommitteePeerDescriptor = {
  readonly peerId: string;
  readonly signerIndex?: number;
  readonly daVkeyHex?: string;
  readonly multiaddrs?: readonly string[];
};

export type CommitteeSubmitPayloadRequest = {
  readonly headerHash: string;
  readonly payloadEnvelopeCbor: Buffer;
  readonly availabilityCommitment: DaAvailabilityCommitmentData;
  readonly availabilityCommitmentCbor: Buffer;
};

export type CommitteeSubmitPayloadResult =
  | {
      readonly accepted: true;
      /** Packed 65-byte `(signer_index_u8 || ed25519_sig_64B)` witness. */
      readonly signatureWitness: Buffer;
      readonly availabilityCommitmentCbor?: Buffer;
    }
  | {
      readonly accepted: false;
      readonly detail: string;
      readonly retryable?: boolean;
    };

/** Internal I/O port 1: committee libp2p transport (production or in-memory). */
export type CommitteeLibp2pPort = {
  readonly peers: readonly CommitteePeerDescriptor[];
  submitPayload(
    peer: CommitteePeerDescriptor,
    request: CommitteeSubmitPayloadRequest,
    signal?: AbortSignal,
  ): Promise<CommitteeSubmitPayloadResult>;
  fetchPayload(
    peer: CommitteePeerDescriptor,
    headerHash: string,
    signal?: AbortSignal,
  ): Promise<Buffer | null>;
  ping?(peer: CommitteePeerDescriptor, signal?: AbortSignal): Promise<boolean>;
};

export type CelestiaSubmitBlobRequest = {
  readonly namespaceBase64: string;
  readonly dataBase64: string;
  readonly shareVersion: number;
  readonly commitmentBase64: string;
  readonly gasPrice?: number;
};

export type CelestiaGetBlobRequest = {
  readonly height: bigint;
  readonly namespaceBase64: string;
  readonly commitmentBase64: string;
};

export type CelestiaGetBlobResponse = {
  readonly dataBase64: string;
  readonly namespaceBase64?: string;
  readonly commitmentBase64?: string;
  readonly shareVersion?: number;
};

/** Internal I/O port 2: Celestia JSON-RPC transport (HTTP fetch or mock/fake). */
export type CelestiaRpcPort = {
  submitBlob(
    request: CelestiaSubmitBlobRequest,
    signal?: AbortSignal,
  ): Promise<bigint>;
  getBlob(
    request: CelestiaGetBlobRequest,
    signal?: AbortSignal,
  ): Promise<CelestiaGetBlobResponse | null>;
  getNetworkHeadHeight(signal?: AbortSignal): Promise<bigint>;
};

export type CommitteeCommitL1Context = {
  readonly daParamsOutRef: DaOutRef;
  /** Concatenated 32-byte Ed25519 verification keys in canonical committee order. */
  readonly committeeVkeysHex: string;
  readonly daThreshold: number;
  readonly poolOutRef: DaOutRef;
  readonly poolStatus: "Bonded" | "Withdrawing";
  readonly poolLovelace: bigint;
  readonly poolFloorLovelace: bigint;
  readonly daBondLovelace: bigint;
};

/** Internal I/O port 3: read-only L1 queries used by `CommitteeDaBackend`. */
export type CommitteeL1ReadPort = {
  readCommitContext(signal?: AbortSignal): Promise<CommitteeCommitL1Context>;
  readPublishedPayload?(
    ref: DaBlockRef,
    signal?: AbortSignal,
  ): Promise<Buffer | null>;
  recoverCommitment?(
    headerHash: string,
    commitTxHash?: string,
    signal?: AbortSignal,
  ): Promise<DaAvailabilityCommitmentData>;
};
