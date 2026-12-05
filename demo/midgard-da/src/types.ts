import type { DaPayloadEmissionMode } from "@al-ft/midgard-core/da-payload-sizing";

export type DaScheme = "committee-v1" | "celestia-v1";

/** Lucid-free out-reference for DA verifier extra reference inputs. */
export type DaOutRef = {
  readonly txHash: string;
  readonly outputIndex: number;
};

/** Final transaction layout handed into `DaCommitProof.encodeVerifierRedeemer`. */
export type DaCommitTxLayout = {
  refInputIndexOf(outRef: DaOutRef): number;
};

/**
 * Scheme-neutral commitment proof produced by `DaPublisher.publish()` and
 * consumed directly by `buildCommitBlockHeaderTxProgram`.
 */
export type DaCommitProof = {
  readonly scheme: DaScheme;
  readonly daCommitment: Buffer;
  readonly verifierScriptHash: string;
  readonly extraRefInputs: readonly DaOutRef[];
  /** Additional Cardano payment key hashes that must appear in `required_signers`. */
  readonly extraRequiredSigners?: readonly string[];
  encodeVerifierRedeemer(layout: DaCommitTxLayout): string;
};

/** On-chain availability-challenge state of a committed state-queue node. */
export type DaChallengeStatus =
  | { readonly kind: "Challenged"; readonly challengeAssetName: string }
  | { readonly kind: "Published"; readonly terminalCommitment: string };

/** Scheme-neutral reference identifying a committed block's DA artifact. */
export type DaBlockRef = {
  readonly headerHash: string;
  readonly daCommitment: Buffer;
  readonly challengeStatus?: DaChallengeStatus | null;
  readonly commitTxHash?: string;
};

/** Cryptographically verified DA block returned by `DaReader.fetch()`. */
export type VerifiedDaBlock = {
  readonly headerHash: string;
  readonly payloadEnvelopeCbor: Buffer;
  readonly payloadInnerCbor: Buffer;
  readonly daCommitment: Buffer;
  readonly source: string;
};

export type DaFetchOptions = {
  readonly signal?: AbortSignal;
  readonly timeoutMs?: number;
  readonly allowL1Fallback?: boolean;
};

export type DaPublishInput = {
  readonly headerHash: string;
  readonly payloadEnvelopeCbor: Buffer;
};

export type DaPublishOptions = {
  readonly signal?: AbortSignal;
  readonly timeoutMs?: number;
};

export type DaPreflightReport = {
  readonly ok: boolean;
  readonly scheme: DaScheme;
  readonly detail: string;
  /** Read by the sequencer's startup retry, which finds the report on the error's cause chain. */
  readonly retryable?: boolean;
  readonly metrics?: Readonly<Record<string, number | string | boolean>>;
};

export type DaResponseGeometry = {
  readonly chunkByteLength: number;
  readonly trancheByteLength: number;
  readonly maxTrancheCount: number;
};

export type DaTrancheDescriptorData = {
  readonly tranche_index: bigint;
  readonly start_offset: bigint;
  readonly byte_length: bigint;
  readonly chunk_count: bigint;
  readonly chunk_commitment: string;
  readonly terminal_accumulator: string;
};

export type DaAvailabilityCommitmentData = {
  readonly version: bigint;
  readonly deployment_identity: string;
  readonly header_hash: string;
  readonly payload_byte_length: bigint;
  readonly response_geometry: {
    readonly chunk_byte_length: bigint;
    readonly tranche_byte_length: bigint;
    readonly max_tranche_count: bigint;
  };
  readonly tranche_descriptors: readonly DaTrancheDescriptorData[];
};

/**
 * Read-only availability-challenge capability exposed only by schemes that
 * support interactive L1 availability challenges (`committee-v1`).
 * Never holds challenger keys or builds/submits L1 transactions.
 */
export type AvailabilityChallengeCapability = {
  readonly availabilityChallengePolicyId: string;
  readonly daBondPoolPolicyId: string;
  readonly daVerifierScriptHash: string;
  readonly responseGeometry: DaResponseGeometry;
  recoverAttestedCommitment(
    headerHash: string,
    commitTxHash?: string,
    signal?: AbortSignal,
  ): Promise<DaAvailabilityCommitmentData>;
};

/** Keyless DA reader used by `mg-node`, `mg-challenger`, and `midgard-replica`. */
export type DaReader = {
  readonly scheme: DaScheme;
  readonly deploymentIdentity: string;
  readonly maxEnvelopeBytes: number;
  readonly availabilityChallenge?: AvailabilityChallengeCapability;
  fetch(ref: DaBlockRef, opts?: DaFetchOptions): Promise<VerifiedDaBlock>;
  preflight(opts?: {
    readonly signal?: AbortSignal;
  }): Promise<DaPreflightReport>;
};

/** DA publisher used by `mg-sequencer` before submitting `CommitBlockHeader`. */
export type DaPublisher = DaReader & {
  maxPayloadInnerBytes(mode?: DaPayloadEmissionMode): number;
  publish(
    input: DaPublishInput,
    opts?: DaPublishOptions,
  ): Promise<DaCommitProof>;
};

/** Per-replay singleflight + verified-block cache backed by a `DaReader`. */
export type DaReadSnapshot = {
  fetch(ref: DaBlockRef, opts?: DaFetchOptions): Promise<VerifiedDaBlock>;
  peek(headerHash: string): VerifiedDaBlock | undefined;
  readonly size: number;
};
