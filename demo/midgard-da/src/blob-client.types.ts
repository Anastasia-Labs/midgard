import type { DaEntry } from "@al-ft/midgard-core/da-blob";
import type { GossipSub } from "@libp2p/gossipsub";
import type { Libp2p } from "@libp2p/interface";

import type {
  DaBlobClientTransaction,
  DaTransactionCut,
} from "./blob-client.book.js";
import type { DaBlobClientMember } from "./blob-client.connections.js";
import type { DaBlobClientProof } from "./blob-client.proof.js";
import type { DaTimer } from "./blob-net.kept-connection.js";
import type { DaBlobStore } from "./blob-store.js";
import type { CommitteeCommitL1Context } from "./ports.js";
import type { DaResponseGeometry } from "./types.js";

/** Sealed blocks, kept by the caller. A header hash is 28 bytes; a manifest
 * is its encoded bytes. */
export type DaSealedBlockStore = {
  /** The manifest stored for a header hash. */
  get(headerHash: Uint8Array): Promise<Uint8Array | undefined>;
  /** Stores the manifest of a header hash, durable once it resolves. The
   * client stores one manifest per header hash, once. */
  put(
    headerHash: Uint8Array,
    manifest: Uint8Array,
    blockTimeMs: number,
  ): Promise<void>;
  /** The manifests of sealed blocks that have not landed. */
  unlanded(): Promise<readonly { manifest: Uint8Array; blockTimeMs: number }[]>;
  /** Those of `blobIds` that some stored manifest names, found by id. */
  named(blobIds: readonly Uint8Array[]): Promise<readonly Uint8Array[]>;
};

export type DaBlobClientInit = {
  /** A started node whose gossipsub has `daGossipsubOptions`. The client
   * installs `hangUpOnLostGossipStream` on it; the caller does not. */
  readonly node: Pick<
    Libp2p<{ pubsub: GossipSub }>,
    "services" | "use" | "handle" | "unhandle" | "dial"
  >;
  readonly deploymentFingerprint: Uint8Array;
  /** What `CommitmentV1` binds: the deployment identity and geometry. */
  readonly deploymentIdentity: string;
  readonly responseGeometry: DaResponseGeometry;
  readonly members: readonly DaBlobClientMember[];
  readonly readCommitContext: (
    signal?: AbortSignal,
  ) => Promise<CommitteeCommitL1Context>;
  readonly blobStore: DaBlobStore;
  readonly sealedBlocks: DaSealedBlockStore;
  readonly timer?: DaTimer;
};

/** A block at seal: its header, its transactions with their bytes, and the
 * entries the commit step made. */
export type DaBlobClientBlock = {
  readonly blockTimeMs: number;
  readonly header: Uint8Array;
  readonly transactions: readonly DaBlobClientTransaction[];
  readonly entries: readonly DaEntry[];
};

export type DaBlobClientHealth = {
  /** The client's blobs in no block at threshold. */
  readonly outstandingBlobs: number;
  /** Whether `accept` has stopped cutting. */
  readonly cuttingStopped: boolean;
  readonly recoveryRounds: number;
  /** Completed blob response bytes since startup, including repeats and
   * discarded offers. Excludes framing, manifests and protocol traffic. */
  readonly uploadedBlobBytes: number;
  /** Members holding a first-hop place: connected once its gossip stream
   * is open. */
  readonly firstHopPeers: readonly {
    readonly peerId: string;
    readonly connected: boolean;
    readonly behind: boolean;
  }[];
};

export type DaBlobClient = {
  /** Freeze this selection's cuts and start a fresh one. Seals consume
   * selections in the same order, one per distinct header. */
  advanceSelection(): Promise<void>;
  /** Abandon every unsealed selection of a terminated commit worker. */
  discardSelection(): Promise<void>;
  /** Selected transactions, in block construction order. */
  accept(transactions: readonly DaBlobClientTransaction[]): Promise<void>;
  /** Closes the open blob where a block is expected to end. */
  mark(): Promise<void>;
  /** Reads the current selection's transaction cuts without retiring the selection. */
  transactionCuts(): readonly DaTransactionCut[];
  /** Stable transition steps paired with their event-to-step entries, in
   * the order used at seal. The last batch closes the partial trace blob. */
  trace(entries: readonly DaEntry[], final: boolean): Promise<void>;
  /** Resolves at the committee's threshold; rejects as retryable at the
   * attempt deadline. One seal per header hash at a time. */
  seal(
    block: DaBlobClientBlock,
    signal?: AbortSignal,
  ): Promise<DaBlobClientProof>;
  health(): DaBlobClientHealth;
  /** Ends connections, timers and seals in flight. */
  stop(): Promise<void>;
};
