export const HASH_BYTES = 32;
export const ZERO_EPOCH = Buffer.alloc(16);
/** Canonical empty MPF root (BLAKE2b-256 of the empty byte string). */
export const NATIVE_MPF_EMPTY_ROOT =
  "0e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a8" as const;

export const NATIVE_MPF_RPC_MAGIC = "MGRP" as const;
export const NATIVE_MPF_RPC_SCHEMA = 2 as const;
export const NATIVE_MPF_RPC_DIGEST_DOMAIN = "MIDGARD-MPF-OWNER-RPC-V2" as const;
/** The schema of a replay the block journal keeps (its event log and roots). */
export const NATIVE_MPF_REPLAY_SCHEMA = 1 as const;

export const NATIVE_MPF_OWNER_DEFAULT_CAPS = {
  maxFrameBytes: 256 * 1024 * 1024,
  maxChunkBytes: 16 * 1024 * 1024,
  maxGeneratedNodes: 4_000_000,
  maxGeneratedBytes: 1024 * 1024 * 1024,
  maxEvents: 250_000,
  maxOps: 1_000_000,
  maxActiveGenerations: 2,
  handshakeTimeoutMs: 5_000,
  requestTimeoutMs: 120_000,
  applyTimeoutMs: 60_000,
  promotionTimeoutMs: 120_000,
  shutdownTimeoutMs: 10_000,
} as const;

/** Minimum/baseline byte budget of the sequencer child's trie node cache (1 GiB). */
export const NATIVE_MPF_OWNER_NODE_CACHE_BYTES = 1024 * 1024 * 1024;

/** Maximum NeedNodes rounds per apply: 64 nibbles + leaf + delete-collapse sibling. */
export const NATIVE_MPF_APPLY_MAX_NODE_ROUNDS = 64 + 1 + 1;

export const enum NativeMpfRpcKind {
  Hello = 1,
  HelloAck = 2,
  SetRoot = 3,
  Ready = 6,
  Fork = 7,
  Forked = 8,
  ApplyEvents = 9,
  Applied = 10,
  Discard = 11,
  Discarded = 12,
  PreparePromotion = 13,
  PromotionChunk = 14,
  PromotionEnd = 15,
  PromotionCommitted = 16,
  Diagnostics = 17,
  DiagnosticsResult = 18,
  Ping = 19,
  Pong = 20,
  Shutdown = 21,
  ShutdownAck = 22,
  Error = 23,
  NeedNodes = 24,
  ProvideNodes = 25,
  NodesProvided = 26,
  BuildScratchRoot = 27,
  ScratchRoot = 28,
  PromoteEpoch = 29,
  EpochPromoted = 30,
  RewindToRoot = 31,
  RootRewound = 32,
  PruneBeforeEpoch = 33,
  EpochPruned = 34,
  RetainRoots = 35,
  RootsRetained = 36,
  ApplyIncremental = 37,
  ProveWitness = 39,
  WitnessProof = 40,
  ReadNodes = 41,
  NodesRead = 42,
  AdoptRoot = 43,
  RootAdopted = 44,
  UtxoOp = 45,
  UtxoResult = 46,
  MetaOp = 47,
  MetaResult = 48,
  AdoptRootChunk = 49,
  ReadMembership = 50,
  Membership = 51,
  ForkRetained = 52,
  AdoptRetained = 53,
  ApplyChild = 54,
}

export type NativeMpfRpcFrame = {
  readonly schema: typeof NATIVE_MPF_RPC_SCHEMA;
  readonly kind: NativeMpfRpcKind;
  readonly requestId: bigint;
  readonly ownerEpoch: Uint8Array;
  readonly payload: Uint8Array;
};

export type NativeMpfGenerationHandle = {
  readonly ownerEpoch: Uint8Array;
  readonly generationId: Uint8Array;
  readonly baseRoot: string;
};

export type NativeMpfApplyResult = {
  readonly handle: NativeMpfGenerationHandle;
  readonly candidateRoot: string;
  readonly eventRoots: readonly string[];
  readonly eventLogDigest: string;
  readonly proofArenaDurationNs: number;
  readonly mutationDurationNs: number;
};

export type PersistedNativeMpfReplay = {
  readonly schema: typeof NATIVE_MPF_REPLAY_SCHEMA;
  readonly ownerBinarySha256: string;
  readonly baseRoot: string;
  readonly candidateRoot: string;
  readonly eventLog: Uint8Array;
  readonly eventLogDigest: string;
  readonly eventRoots: Uint8Array;
  readonly eventCount: number;
};

export type NativeMpfOwnerDiagnostics = {
  readonly ownerEpoch: Uint8Array;
  readonly durableRoot: string;
  readonly cachedNodes: number;
  readonly cachedBytes: number;
  readonly activeGenerations: number;
  readonly generatedNodes: number;
  readonly generatedBytes: number;
  readonly rssBytes: number;
  readonly peakRssBytes: number;
  readonly childRestarts: number;
};

export type NativeMpfWitnessMode = "auto" | "membership" | "non-membership";

export type NativeMpfWitnessResult = {
  readonly found: boolean;
  readonly value?: Buffer;
  readonly proofCbor: Buffer;
};

export interface NativeMpfOwnerClient {
  fork(baseRoot: string): Promise<NativeMpfGenerationHandle>;
  applyEvents(
    handle: NativeMpfGenerationHandle,
    eventLog: Uint8Array,
  ): Promise<NativeMpfApplyResult>;
  /** Begin a whole subsequent header on the same commit fork. */
  applyChild?(
    handle: NativeMpfGenerationHandle,
    eventLog: Uint8Array,
  ): Promise<NativeMpfApplyResult>;
  applyIncremental?(
    handle: NativeMpfGenerationHandle,
    eventLog: Uint8Array,
  ): Promise<NativeMpfApplyResult>;
  discard(handle: NativeMpfGenerationHandle): Promise<void>;
  /** Stateless native PHAS root build over encoded (key, value) pairs. */
  buildScratchRoot?(
    entries: readonly { readonly key: Buffer; readonly value: Buffer }[],
  ): Promise<string>;
  /** Native MPF inclusion / non-inclusion proof generation from a retained root. */
  proveWitness?(
    root: string,
    key: Buffer,
    mode?: NativeMpfWitnessMode,
  ): Promise<NativeMpfWitnessResult>;
}

export type NativeMpfCanonicalRootRecovery = Readonly<{
  recoveryId: string;
  expectedRoot: string;
  targetRoot: string;
}>;

export class NativeMpfRootNotRetained extends Error {
  readonly _tag = "NativeMpfRootNotRetained";
  constructor(
    readonly targetRoot: string,
    options?: ErrorOptions,
  ) {
    super(
      `Native MPF canonical recovery target root ${targetRoot} is not retained; refusing to restore`,
      options,
    );
  }
}

export class NativeMpfRestoreReadFailed extends Error {
  readonly _tag = "NativeMpfRestoreReadFailed";
  constructor(
    readonly targetRoot: string,
    options: ErrorOptions & { readonly cause: unknown },
  ) {
    super(
      `Native MPF canonical recovery could not read whether the native MPF store retains target root ${targetRoot}: ${options.cause instanceof Error ? options.cause.message : String(options.cause)}`,
      options,
    );
  }
}

export class NativeMpfClosureIncomplete extends Error {
  readonly _tag = "NativeMpfClosureIncomplete";
  constructor(
    readonly root: string,
    readonly missing: readonly string[],
  ) {
    super(
      `Native MPF store is missing ${missing.length.toString()} trie node(s) under root ${root} that the apply needs, first ${missing[0] ?? ""}`,
    );
  }
}

export type NativeMpfMutationRefusalReason = "present" | "absent";

/** Raised by the native MPF child when an insert hits a present key or a delete hits an absent key. */
export class NativeMpfMutationRefused extends Error {
  readonly _tag = "NativeMpfMutationRefused";
  constructor(
    readonly reason: NativeMpfMutationRefusalReason,
    readonly keyHex: string,
    options?: ErrorOptions,
  ) {
    super(
      reason === "present"
        ? `Native MPF key already exists: ${keyHex}`
        : `Native MPF key is absent: ${keyHex}`,
      options,
    );
  }
}

/** The owner refused one request and serves on: the child answered it with an
 * Error frame, or the client did not send it because its frame is over
 * `maxFrameBytes`. A closed client, a timeout, a child exit and a response
 * the client cannot read are not refusals. */
export class NativeMpfRequestRefused extends Error {
  readonly _tag = "NativeMpfRequestRefused";
}

export const assertNativeMpfHashHex = (value: string, field: string): void => {
  if (!/^[0-9a-f]{64}$/.test(value)) {
    throw new Error(`${field} must be canonical 32-byte lowercase hex`);
  }
};

export const assertNativeMpfOpaqueId = (
  value: Uint8Array,
  field: string,
): void => {
  if (value.byteLength !== 16) {
    throw new Error(`${field} must contain exactly 16 bytes`);
  }
};

export const assertNativeMpfGenerationHandle = (
  handle: NativeMpfGenerationHandle,
): void => {
  assertNativeMpfOpaqueId(handle.ownerEpoch, "ownerEpoch");
  assertNativeMpfOpaqueId(handle.generationId, "generationId");
  assertNativeMpfHashHex(handle.baseRoot, "baseRoot");
};

export const assertBufferLength = (
  value: Uint8Array,
  length: number,
  field: string,
): Buffer => {
  const buffer = Buffer.isBuffer(value)
    ? value
    : Buffer.from(value.buffer, value.byteOffset, value.byteLength);
  if (buffer.byteLength !== length) {
    throw new Error(`${field} must contain exactly ${length.toString()} bytes`);
  }
  return buffer;
};
