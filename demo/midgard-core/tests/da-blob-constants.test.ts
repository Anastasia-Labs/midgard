import { describe, expect, it } from "vitest";

import * as constants from "../src/da-blob.constants.js";
import {
  daBlobGossipTopicId,
  daBlobProtocolId,
  daFirstHopPeerCount,
} from "../src/da-blob.constants.js";
import { daGossipTopic } from "../src/da-transport.parse-public-retained-da-profile.js";

const fingerprint = "ab".repeat(28);

describe("DA blob names", () => {
  it.each([
    ["blob-offers", `/midgard/${fingerprint}/da/blob-offers/1`],
    ["block-manifests", `/midgard/${fingerprint}/da/block-manifests/1`],
    ["attestations", `/midgard/${fingerprint}/da/attestations/1`],
  ] as const)("names gossip topic %s %s", (topic, id) => {
    expect(daBlobGossipTopicId(fingerprint, topic)).toBe(id);
  });

  it("keeps the attestations topic the existing one", () => {
    expect(daBlobGossipTopicId(fingerprint, "attestations")).toBe(
      daGossipTopic(fingerprint, "attestations"),
    );
  });

  it.each([
    ["blob-have", `/midgard/${fingerprint}/da/blob-have/1`],
    ["blob-by-id", `/midgard/${fingerprint}/da/blob-by-id/1`],
    ["manifest-by-header", `/midgard/${fingerprint}/da/manifest-by-header/1`],
  ] as const)("names protocol %s %s", (protocol, id) => {
    expect(daBlobProtocolId(Buffer.from(fingerprint, "hex"), protocol)).toBe(
      id,
    );
  });

  it("refuses a name that is not one of the new ones", () => {
    expect(() =>
      daBlobProtocolId(fingerprint, "payload-submit" as never),
    ).toThrow(/not supported/u);
    expect(() =>
      daBlobGossipTopicId(fingerprint, "payload-announcements" as never),
    ).toThrow(/not supported/u);
  });
});

describe("first-hop peer count", () => {
  it.each([
    // Committees at the governor's minimum threshold.
    [4, 3, 4],
    [11, 8, 4],
    [12, 8, 5],
    [21, 14, 8],
    // Capped at the committee.
    [3, 2, 3],
    [2, 2, 2],
    [1, 1, 1],
    // A low threshold needs more peers to reach an honest one.
    [10, 1, 10],
  ])("is %i members, threshold %i: %i peers", (n, t, k) => {
    expect(daFirstHopPeerCount(n, t)).toBe(k);
  });

  it.each([
    [5, 0],
    [5, 6],
    [5.5, 3],
  ])("refuses %d members with threshold %d", (n, t) => {
    expect(() => daFirstHopPeerCount(n, t)).toThrow(RangeError);
  });
});

describe("DA blob constants", () => {
  it("carry the design's values", () => {
    const values = Object.fromEntries(
      Object.entries(constants).filter(([name]) => name.startsWith("DA_")),
    );
    expect(values).toEqual({
      DA_BLOB_MESSAGE_VERSION: 1,
      DA_BLOB_ID_LENGTH: 32,
      DA_BLOB_MAX_BYTES: 1_048_576,
      DA_BLOB_MAX_INNER_BYTES: 1_048_576,
      DA_BLOB_CLOSE_INNER_BYTES: 1_044_450,
      DA_BLOB_ZSTD_LEVEL: 1,
      DA_BLOCK_MAX_BLOBS: 256,
      DA_BLOCK_MAX_BYTES: 67_108_864,
      DA_BLOB_OFFER_MAX_BLOBS: 1_024,
      DA_BLOB_HAVE_MAX_IDS: 2_048,
      DA_GOSSIP_MESSAGE_MAX_BYTES: 65_536,
      DA_GOSSIP_OUTBOUND_BUFFER_BYTES: 1_048_576,
      DA_ATTESTATION_MAX_SIGNER_INDEX: 255,
      DA_PEER_REMEMBERED_BLOB_IDS: 2_048,
      DA_PEER_MAX_REQUESTS_IN_FLIGHT: 8,
      DA_HOLD_BACK_BLOBS: 32,
      DA_SUSPECT_AFTER_MS: 5_000,
      DA_READER_REQUEST_LIMIT_MS: 120_000,
      DA_REDIAL_DELAYS_MS: [1_000, 2_000, 4_000, 8_000],
      DA_FIRST_HOP_BEHIND_AFTER_MS: 5_000,
      DA_RECOVERY_REPUBLISH_MS: 5_000,
      DA_SEAL_ATTEMPT_DEADLINE_MS: 30_000,
      DA_FIRST_HOP_ANNOUNCE_PEERS: 2,
      DA_FIRST_HOP_MIN_PEERS: 4,
      DA_GOSSIP_PARAMETERS: {
        meshTarget: 6,
        meshLow: 4,
        meshHigh: 12,
        floodPublish: true,
        peerExchange: false,
        maxMessageBytes: 65_536,
      },
      DA_PRODUCER_MAX_UNSIGNED_BLOBS: 256,
      DA_PRODUCER_MAX_OFFERED_IDS: 2_048,
      DA_PRODUCER_MAX_OPEN_BLOCKS: 256,
      DA_SEQUENCER_BACKPRESSURE_BLOBS: 128,
      DA_MANIFEST_WINDOW_MS: 960_000,
      DA_WANTED_HEADERS_MAX: 1_024,
      DA_L1_READ_PAGE_ROWS: 1_024,
      DA_EXPIRY_MAX_PAGES_PER_STEP: 4,
      DA_BACKFILL_MAX_IN_FLIGHT: 32,
    });
  });
});
