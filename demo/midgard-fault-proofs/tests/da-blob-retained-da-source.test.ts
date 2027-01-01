import { randomBytes } from "node:crypto";

import { computeHash28 } from "@al-ft/midgard-core/codec/hash";
import {
  concatDaBlobs,
  DA_SUSPECT_AFTER_MS,
  daBlobId,
  encodeDaBlob,
  encodeDaEntryList,
} from "@al-ft/midgard-core/da-blob";
import { encodeDaManifestByHeaderResponse } from "@al-ft/midgard-core/da-messages";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  serveDaBlobById,
  serveDaManifestByHeader,
} from "@al-ft/midgard-da/blob-net";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  deferred,
  libp2pNodes,
  streamClosed,
} from "@al-ft/midgard-test-support/libp2p-nodes";
import type { Libp2p } from "@libp2p/interface";
import { describe, expect, it } from "vitest";

import type { RetainedDaPayloadSourceResult } from "../src/transition-trace/fetch.admit-retained-da-provenance.js";
import { DaBlobRetainedDaSource } from "../src/transition-trace/fetch.da-blob-retained-da-source.js";
import { retainedDaPayloadCommitmentVerifier } from "../src/transition-trace/fetch.verify-retained-da-payload.js";
import { handClock } from "./support/da-blob-network.js";

const FINGERPRINT = "ab".repeat(28);

const AUTHORITY: SDKDa.DaPayloadAvailabilityAuthority = {
  deploymentIdentity: "c7".repeat(28),
  responseGeometry: SDKDa.availabilityResponseGeometry({
    chunkByteLength: 4096,
    trancheByteLength: 64 * 1024,
    maxTrancheCount: 1024,
  }),
};

const startNode = libp2pNodes(DA_TRANSPORT_LIMITS);

type StoredBlock = Awaited<ReturnType<typeof storedBlock>>;

/** A block stored as `count` blobs, with a verifier for the commitment that
 * binds its bytes. */
const storedBlock = async (count: number) => {
  const header = randomBytes(96);
  const headerHash = computeHash28(header).toString("hex");
  const blobs = await Promise.all(
    Array.from({ length: count }, () =>
      encodeDaBlob(
        encodeDaEntryList([{ kind: "transaction", tx: randomBytes(200) }]),
      ),
    ),
  );
  const bytes = concatDaBlobs(blobs);
  return {
    headerHash,
    blobs,
    bytes,
    /** The encoded `manifest-by-header` answer listing `listed`. */
    manifest: (listed: readonly Buffer[] = blobs) =>
      encodeDaManifestByHeaderResponse({
        status: "found",
        value: {
          deploymentFingerprint: Buffer.from(FINGERPRINT, "hex"),
          header,
          blobs: listed.map((blob) => ({
            blobId: daBlobId(blob),
            byteLength: blob.length,
          })),
        },
      }),
    verifier: retainedDaPayloadCommitmentVerifier(
      SDKDa.buildDaAvailabilityCommitment({
        ...AUTHORITY,
        headerHash,
        payload: bytes,
      }),
    ),
    held: (blobId: Buffer) =>
      blobs.find((blob) => daBlobId(blob).equals(blobId)),
  };
};

type Lookups = {
  readonly manifest?: (headerHash: Buffer) => Promise<Uint8Array | undefined>;
  readonly blob?: (blobId: Buffer) => Promise<Uint8Array | undefined>;
};

/** A node serving `block` through the real servers, or what `lookups` say. */
const servingNode = async (block: StoredBlock, lookups: Lookups = {}) => {
  const node = await startNode();
  await serveDaManifestByHeader(
    node,
    FINGERPRINT,
    lookups.manifest ?? (() => Promise.resolve(block.manifest())),
  );
  await serveDaBlobById(
    node,
    FINGERPRINT,
    lookups.blob ?? ((blobId) => Promise.resolve(block.held(blobId))),
  );
  return node;
};

const never = () => new Promise<undefined>(() => undefined);

/** A reader on its own node that dials each serving node by address. */
const reader = async (servers: readonly Libp2p[], clock = handClock()) => {
  const node = await startNode();
  const addresses = new Map(
    servers.map((server) => [server.peerId.toString(), server.getMultiaddrs()]),
  );
  const source = new DaBlobRetainedDaSource({
    deploymentFingerprint: FINGERPRINT,
    peers: servers.map((server) => ({ peerId: server.peerId.toString() })),
    connect: (peer, signal) =>
      node.dial(addresses.get(peer.peerId) ?? [], { signal }),
    timer: clock.timer,
  });
  return { node, source, clock };
};

/** Resolves once every stream on the node's connections has closed; a
 * request the fetch left open keeps it waiting. */
const streamsClosed = async (node: Libp2p) => {
  await Promise.all(
    node
      .getConnections()
      .flatMap((connection) => connection.streams)
      .map(streamClosed),
  );
};

const fetched = (result: RetainedDaPayloadSourceResult) => {
  if (!result.ok) {
    throw new Error(`fetch failed: ${JSON.stringify(result.attempts)}`);
  }
  return result;
};

const statuses = (result: RetainedDaPayloadSourceResult, names: Libp2p[]) =>
  result.attempts.map(
    (attempt) =>
      `${names.findIndex((node) => node.peerId.toString() === attempt.sourcePeerId).toString()} ${attempt.protocol} ${attempt.status}`,
  );

describe("fetching a block stored as blobs over libp2p", () => {
  it("fetches the blobs from several peers at once into bytes the commitment binds", async () => {
    const block = await storedBlock(6);
    const asked = new Set<number>();
    const twoAsked = deferred();
    const servers = await Promise.all(
      [0, 1, 2].map((index) =>
        servingNode(block, {
          blob: async (blobId) => {
            asked.add(index);
            if (asked.size >= 2) {
              twoAsked.resolve();
            }
            await twoAsked.promise;
            return block.held(blobId);
          },
        }),
      ),
    );
    const { node, source, clock } = await reader(servers);

    const result = fetched(
      await source.fetchPayloadByHeaderHash(block.headerHash, {
        verifyPayload: block.verifier,
      }),
    );

    expect(result.payloadEnvelopeCbor.equals(block.bytes)).toBe(true);
    expect(result.attempts).toEqual([]);
    expect(asked.size).toBe(3);
    expect(clock.pending()).toBe(0);
    await streamsClosed(node);
  });

  it("fetches the block when a peer serves wrong bytes for a blob, and records that peer", async () => {
    const block = await storedBlock(3);
    let lies = 0;
    const servers = [
      await servingNode(block, {
        blob: (blobId) => {
          lies += 1;
          return Promise.resolve(
            Buffer.concat([
              block.held(blobId) ?? Buffer.alloc(0),
              Buffer.of(0),
            ]),
          );
        },
      }),
      await servingNode(block),
      await servingNode(block),
    ];
    const { source } = await reader(servers);

    const result = fetched(
      await source.fetchPayloadByHeaderHash(block.headerHash, {
        verifyPayload: block.verifier,
      }),
    );

    expect(result.payloadEnvelopeCbor.equals(block.bytes)).toBe(true);
    // How many blobs the liar is asked for depends on which manifest
    // arrives first; each of its answers is one attempt.
    expect(lies).toBeGreaterThan(0);
    expect(statuses(result, servers)).toEqual(
      Array.from({ length: lies }, () => "0 blob-by-id invalid_content"),
    );
  });

  it("uses the next peer's manifest when the bytes built from one are refused", async () => {
    const block = await storedBlock(3);
    const blobAsked = deferred();
    const blob = (blobId: Buffer) => {
      blobAsked.resolve();
      return Promise.resolve(block.held(blobId));
    };
    const honestManifest = async () => {
      await blobAsked.promise;
      return block.manifest();
    };
    const servers = [
      await servingNode(block, {
        manifest: () =>
          Promise.resolve(block.manifest([...block.blobs].reverse())),
        blob,
      }),
      await servingNode(block, { manifest: honestManifest, blob }),
      await servingNode(block, { manifest: honestManifest, blob }),
    ];
    const { source } = await reader(servers);

    const result = fetched(
      await source.fetchPayloadByHeaderHash(block.headerHash, {
        verifyPayload: block.verifier,
      }),
    );

    expect(result.payloadEnvelopeCbor.equals(block.bytes)).toBe(true);
    expect(result.sourcePeerId).not.toBe(servers[0].peerId.toString());
    expect(statuses(result, servers)).toEqual([
      "0 manifest-by-header failed_verification",
    ]);
  });

  it("asks another peer after the limit when one never answers, and aborts that request at the end", async () => {
    const block = await storedBlock(1);
    const silentAsked = deferred();
    const silent = await servingNode(block, {
      blob: () => {
        silentAsked.resolve();
        return never();
      },
    });
    // The silent peer's manifest comes first, so it has the fewest requests
    // open when the blob is asked for.
    const afterSilentAsked = async () => {
      await silentAsked.promise;
      return block.manifest();
    };
    const servers = [
      silent,
      await servingNode(block, { manifest: afterSilentAsked }),
      await servingNode(block, { manifest: afterSilentAsked }),
    ];
    const { node, source, clock } = await reader(servers);

    const result = source.fetchPayloadByHeaderHash(block.headerHash, {
      verifyPayload: block.verifier,
    });
    await silentAsked.promise;
    // Only the request the silent peer holds is left open, with its two
    // timers.
    await clock.until(2);
    clock.advance(DA_SUSPECT_AFTER_MS);
    const done = fetched(await result);

    expect(done.payloadEnvelopeCbor.equals(block.bytes)).toBe(true);
    expect(statuses(done, servers)).toEqual(["0 blob-by-id timeout"]);
    expect(clock.pending()).toBe(0);
    await streamsClosed(node);
    await streamsClosed(silent);
  });

  it("fails with attempts, leaving nothing open, when no peer has a blob", async () => {
    const block = await storedBlock(3);
    const [held, , missing] = block.blobs.map(daBlobId);
    const lookups: Lookups = {
      // Every peer holds the first blob's request open and lacks the last.
      blob: (blobId) =>
        blobId.equals(held)
          ? never()
          : Promise.resolve(
              blobId.equals(missing) ? undefined : block.held(blobId),
            ),
    };
    const servers = await Promise.all(
      [0, 1, 2].map(() => servingNode(block, lookups)),
    );
    const { node, source, clock } = await reader(servers);

    const result = await source.fetchPayloadByHeaderHash(block.headerHash, {
      verifyPayload: block.verifier,
    });

    expect(result.ok).toBe(false);
    expect(new Set(statuses(result, servers))).toEqual(
      new Set([
        "0 blob-by-id not_found",
        "1 blob-by-id not_found",
        "2 blob-by-id not_found",
      ]),
    );
    expect(result.attempts).toHaveLength(3);
    expect(clock.pending()).toBe(0);
    await streamsClosed(node);
    await Promise.all(servers.map(streamsClosed));
  });

  it("never has more than eight requests open at one peer", async () => {
    const block = await storedBlock(12);
    let open = 0;
    let most = 0;
    const eightOpen = deferred();
    const server = await servingNode(block, {
      blob: async (blobId) => {
        open += 1;
        most = Math.max(most, open);
        if (open === 8) {
          eightOpen.resolve();
        }
        await eightOpen.promise;
        open -= 1;
        return block.held(blobId);
      },
    });
    const { source } = await reader([server]);

    const result = fetched(
      await source.fetchPayloadByHeaderHash(block.headerHash, {
        verifyPayload: block.verifier,
      }),
    );

    expect(result.payloadEnvelopeCbor.equals(block.bytes)).toBe(true);
    // A ninth stream would be refused by the server and show as an attempt.
    expect(result.attempts).toEqual([]);
    expect(most).toBe(8);
  });
});
