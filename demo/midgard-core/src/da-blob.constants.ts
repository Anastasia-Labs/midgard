import { MIDGARD_CONSENSUS_LIMITS } from "./consensus-profile.js";
import {
  DA_TRANSPORT_LIMITS,
  DA_TRANSPORT_PROTOCOL_VERSION,
  DaGossipTopic,
} from "./da-transport.da-libp2p-runtime-manifest.js";
import { exactStringEnumValue } from "./da-transport.enum-label.js";
import { normalizeDaDeploymentFingerprintHex } from "./da-transport.parse-da-libp2p-runtime-manifest-deployment.js";

// Objects on the wire.

/** Version field of every offer and manifest. */
export const DA_BLOB_MESSAGE_VERSION = 1 as const;
/** A blob id is the SHA-256 of the encoded blob. */
export const DA_BLOB_ID_LENGTH = 32;
/** Encoded blob bytes: one response frame. */
export const DA_BLOB_MAX_BYTES = 1_048_576;
/** Entry-list bytes inside one blob, before compression. */
export const DA_BLOB_MAX_INNER_BYTES = 1_048_576;
/** Most entry-list bytes whose zstd envelope is certain to fit
 * DA_BLOB_MAX_BYTES: the cutter closes a blob before passing it. */
export const DA_BLOB_CLOSE_INNER_BYTES = 1_044_450;
/** Compression level the sequencer writes blobs with. */
export const DA_BLOB_ZSTD_LEVEL = 1;
/** Blobs one block lists, and so blobs one manifest names. */
export const DA_BLOCK_MAX_BLOBS = 256;
/** A block's concatenated blob bytes. */
export const DA_BLOCK_MAX_BYTES = MIDGARD_CONSENSUS_LIMITS.maxDaPayloadBytes;
/** Blob references one offer carries. */
export const DA_BLOB_OFFER_MAX_BLOBS = 1_024;
/** Blob ids one `blob-have` frame carries. */
export const DA_BLOB_HAVE_MAX_IDS = 2_048;
/** One encoded gossip message on any of the three topics. */
export const DA_GOSSIP_MESSAGE_MAX_BYTES =
  DA_TRANSPORT_LIMITS.maxGossipMessageBytes;
/** Gossip bytes that may wait for one peer while its connection is
 * saturated: sixteen messages of the largest size. */
export const DA_GOSSIP_OUTBOUND_BUFFER_BYTES = 16 * DA_GOSSIP_MESSAGE_MAX_BYTES;
/** Largest signer index an attestation carries: it is one byte. */
export const DA_ATTESTATION_MAX_SIGNER_INDEX = 255;

// A member's requests for blobs.

/** Blob ids remembered per peer from its announcements, oldest forgotten
 * first. */
export const DA_PEER_REMEMBERED_BLOB_IDS = 2_048;
/** A member's own requests open at one peer. */
export const DA_PEER_MAX_REQUESTS_IN_FLIGHT = 8;
/** Blobs waiting for their entry checks or in flight at peers that are not
 * suspect; no request starts while this many are. */
export const DA_HOLD_BACK_BLOBS = 32;
/** A request open this long makes its peer suspect; one that completes
 * within it clears the mark. */
export const DA_SUSPECT_AFTER_MS = 5_000;
/** A reader aborts its own request once it has been open this long. A
 * reader has at most eight requests of at most 1 MiB open at each peer: at
 * seven peers that is 56 MiB, which a 3.9 Mbit/s link carries in this time,
 * or 7.8 Mbit/s if every request has been repeated once. */
export const DA_READER_REQUEST_LIMIT_MS = 120_000;

// Timers and fan-out.

/** Waits before each redial of a dropped connection; after the last one the
 * last wait repeats. */
export const DA_REDIAL_DELAYS_MS = [1_000, 2_000, 4_000, 8_000] as const;
/** A first-hop peer that has requested nothing this long after an
 * announcement is behind. */
export const DA_FIRST_HOP_BEHIND_AFTER_MS = 5_000;
/** Without threshold, the sequencer republishes a manifest and announces its
 * blobs to every first-hop peer at this interval. */
export const DA_RECOVERY_REPUBLISH_MS = 5_000;
/** A seal without threshold this long fails as retryable. The commit worker
 * seals between a checkpoint that needs three minutes of the commit
 * transaction's validity left and one that needs two, so the step has at
 * most a minute; the worst loss case measured reached threshold in 6.4 s,
 * and this is five recovery rounds. */
export const DA_SEAL_ATTEMPT_DEADLINE_MS = 30_000;
/** First-hop peers that are not behind which the sequencer announces each
 * blob to. */
export const DA_FIRST_HOP_ANNOUNCE_PEERS = 2;
/** Fewest first-hop connections the sequencer keeps, committee permitting. */
export const DA_FIRST_HOP_MIN_PEERS = 4;

/** Gossipsub parameters for the three topics, set here and not inherited
 * from the library. */
export const DA_GOSSIP_PARAMETERS = Object.freeze({
  /** Mesh peers per topic: target, low and high water marks. */
  meshTarget: 6,
  meshLow: 4,
  meshHigh: 12,
  floodPublish: true,
  peerExchange: false,
  maxMessageBytes: DA_GOSSIP_MESSAGE_MAX_BYTES,
});

// A member's quotas, per admitted producer.

/** Blobs held that the member has not signed for. */
export const DA_PRODUCER_MAX_UNSIGNED_BLOBS = 256;
/** Offered blob ids the member does not hold, oldest forgotten first. */
export const DA_PRODUCER_MAX_OFFERED_IDS = 2_048;
/** Blocks that are collecting or rejected; a manifest past it is ignored. */
export const DA_PRODUCER_MAX_OPEN_BLOCKS = 256;
/** Sequencer blobs in no block at threshold at which it stops cutting
 * transactions into blobs: half the members' unsigned-blob quota. */
export const DA_SEQUENCER_BACKPRESSURE_BLOBS = 128;

// A member's L1 work.

/** How far a manifest header's `block_slot` may be after the member's L1
 * tip: twice the longest commit validity range. */
export const DA_MANIFEST_WINDOW_MS = 960_000;
/** Headers on the backfill wanted list; the landing comparison stops while
 * it is full. */
export const DA_WANTED_HEADERS_MAX = 1_024;
/** Queue rows one read takes, for the landing comparison and for expiry. */
export const DA_L1_READ_PAGE_ROWS = 1_024;
/** Expiry pages one retention step takes. */
export const DA_EXPIRY_MAX_PAGES_PER_STEP = 4;
/** Wanted headers backfill fetches at once. */
export const DA_BACKFILL_MAX_IN_FLIGHT = 32;

/** Number of committee members the sequencer keeps connections to, so that
 * with at most `n - t` faulty members one of them is honest. */
export const daFirstHopPeerCount = (
  committeeSize: number,
  threshold: number,
): number => {
  if (
    !Number.isSafeInteger(committeeSize) ||
    !Number.isSafeInteger(threshold) ||
    threshold < 1 ||
    threshold > committeeSize
  ) {
    throw new RangeError(
      "first-hop peer count needs integers 1 <= threshold <= committee size",
    );
  }
  return Math.min(
    committeeSize,
    Math.max(DA_FIRST_HOP_MIN_PEERS, committeeSize - threshold + 1),
  );
};

// Names.

export const DaBlobGossipTopic = {
  blobOffers: "blob-offers",
  blockManifests: "block-manifests",
  attestations: DaGossipTopic.attestations,
} as const;

export type DaBlobGossipTopic =
  (typeof DaBlobGossipTopic)[keyof typeof DaBlobGossipTopic];

export const DaBlobProtocol = {
  blobHave: "blob-have",
  blobById: "blob-by-id",
  manifestByHeader: "manifest-by-header",
} as const;

export type DaBlobProtocol =
  (typeof DaBlobProtocol)[keyof typeof DaBlobProtocol];

const daName = (deploymentFingerprint: string | Uint8Array, name: string) =>
  `/midgard/${normalizeDaDeploymentFingerprintHex(
    deploymentFingerprint,
  )}/da/${name}/${DA_TRANSPORT_PROTOCOL_VERSION}`;

export const daBlobGossipTopicId = (
  deploymentFingerprint: string | Uint8Array,
  topic: DaBlobGossipTopic,
): string =>
  daName(
    deploymentFingerprint,
    exactStringEnumValue(DaBlobGossipTopic, topic, "gossip_topic"),
  );

export const daBlobProtocolId = (
  deploymentFingerprint: string | Uint8Array,
  protocol: DaBlobProtocol,
): string =>
  daName(
    deploymentFingerprint,
    exactStringEnumValue(DaBlobProtocol, protocol, "protocol"),
  );
