import { randomBytes } from "node:crypto";
import { existsSync, readdirSync, rmSync, writeFileSync } from "node:fs";
import { mkdtemp } from "node:fs/promises";
import { join } from "node:path";

import { daBlobId } from "@al-ft/midgard-core/da-blob";
import { loadDaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";
import { decodeDaBlockManifest } from "@al-ft/midgard-core/da-messages";
import { DA_PUBLIC_RETAINED_DA_PROTOCOLS } from "@al-ft/midgard-core/da-transport";
import { requestDaBlob, requestDaManifest } from "@al-ft/midgard-da/blob-net";
import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import type { Connection } from "@libp2p/interface";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p } from "libp2p";
import { Client } from "pg";
import {
  afterAll,
  beforeAll,
  describe,
  expect,
  inject,
  it,
  onTestFinished,
} from "vitest";

import type { PublicRetainedDaConfig } from "../src/config.committee-config.js";
import {
  PublicRetainedDaListener,
  type PublicRetainedDaListenerOptions,
} from "../src/da/libp2p/PublicRetainedDaListener.js";
import {
  CommitteeMember,
  type CommitteeMemberOptions,
} from "../src/member/committee-member.js";
import type { HeldBlocks } from "../src/store/held-blocks.js";
import {
  openPublicRetainedDaBlobs,
  PostgresPublicRetainedDaStore,
} from "../src/store/public-retained-da.js";
import { blockOverPayload } from "./helpers.da-blocks.js";
import { payloadWithEverySource } from "./helpers.da-blocks.transfers.js";
import { makePayloadFixture } from "./helpers.js";
import {
  type LandingBlock,
  landingBlockOf,
  testBlobsOf,
} from "./helpers/backfill-members.js";
import {
  BACKFILL,
  blobRoot,
  openHeldBlocks,
  openHeldBlocksDatabase,
  PRUNE_BOUNDARY,
  storePath,
  writePending,
} from "./helpers/held-blocks.js";
import { FINGERPRINT, notify, until } from "./helpers/member-network-waits.js";
import { nothingRetained } from "./helpers/public-retained-da-listener.js";

/** Long enough for a request on a loaded machine; a request that hangs
 * fails at this deadline instead of at the test's timeout. */
const REQUEST_LIMIT_MS = 15_000;

/** The per-peer request limit this test holds. */
const PEER_REQUESTS = 8;

const listenerConfig = (
  peerId: string,
  limits: PublicRetainedDaConfig["limits"],
): PublicRetainedDaConfig => ({
  peerId,
  privateKeySource: `seed:${"6a".repeat(32)}`,
  listenMultiaddrs: ["/ip4/127.0.0.1/tcp/0"],
  announceMultiaddrs: [],
  protocols: DA_PUBLIC_RETAINED_DA_PROTOCOLS,
  limits,
});

/** Starts a listener on loopback and a client node connected to it; both
 * stop after the test. */
const servedBy = async (
  sources: Pick<PublicRetainedDaListenerOptions, "store" | "blobs">,
  limits: PublicRetainedDaConfig["limits"],
  admissionWaitMs?: number,
): Promise<{
  readonly listener: PublicRetainedDaListener;
  readonly connection: Connection;
}> => {
  const identity = await loadDaLibp2pIdentity(`seed:${"6a".repeat(32)}`);
  const listener = new PublicRetainedDaListener({
    deploymentFingerprint: FINGERPRINT,
    config: listenerConfig(identity.peerId, limits),
    ...sources,
    privateKey: identity.privateKey,
    ...(admissionWaitMs === undefined ? {} : { admissionWaitMs }),
  });
  await listener.start();
  onTestFinished(() => listener.stop());
  const client = await createLibp2p({
    transports: [tcp()],
    connectionEncrypters: [noise()],
    streamMuxers: [yamux()],
  });
  onTestFinished(() => client.stop());
  const connection = await client.dial(
    multiaddr(listener.getMultiaddrs()[0]!),
    { signal: AbortSignal.timeout(REQUEST_LIMIT_MS) },
  );
  return { listener, connection };
};

const signal = () => AbortSignal.timeout(REQUEST_LIMIT_MS);

describe("the public listener's held blocks", () => {
  const suffix = randomBytes(6).toString("hex");
  const readerRole = `${(process.env.MIDGARD_TEST_DATABASE_PREFIX ?? "committee_public_blocks").toLowerCase().replace(/[^a-z0-9_]/gu, "_")}_blocks_reader_${suffix}`;
  let admin: Client;
  let root: string;
  let memberBlobs: DaBlobStore;
  let held: HeldBlocks;
  let reader: PostgresPublicRetainedDaStore;
  /** A block of one blob, one of several, and one whose file is altered. */
  let one: LandingBlock;
  let several: LandingBlock;
  let altered: LandingBlock;

  /** The member's answer for a block it holds and no longer has in memory.
   * A member that has not started answers it from the block's row alone,
   * and reads no other option to do so. */
  const memberManifest = (headerHash: Uint8Array) => {
    const rowOnly: Pick<
      CommitteeMemberOptions,
      "deploymentFingerprint" | "held"
    > = { deploymentFingerprint: FINGERPRINT, held };
    return new CommitteeMember(rowOnly as CommitteeMemberOptions).readManifest(
      headerHash,
    );
  };

  /** Writes the block's blob files to `pending/` and holds it, as backfill
   * does. */
  const hold = async (block: LandingBlock): Promise<void> => {
    const blobs = testBlobsOf(block.blobs);
    await writePending(memberBlobs, blobs);
    await expect(
      held.hold(
        {
          headerHash: block.headerHash,
          header: block.headerBytes,
          commitment: block.commitment,
          blockSlot: block.header.endTime / 1000n,
          blobs: blobs.map((blob) => ({
            blobId: blob.id,
            byteLength: blob.bytes.length,
          })),
        },
        BACKFILL,
      ),
    ).resolves.toMatchObject({ kind: "held" });
  };

  /** A block over `payload`, cut every `entriesPerBlob` entries. */
  const cutBlock = async (
    payload: Parameters<typeof blockOverPayload>[0],
    entriesPerBlob: number,
    blockSlot: bigint,
    order: (blobs: Buffer[]) => Buffer[] = (blobs) => blobs,
  ): Promise<LandingBlock> => {
    const { header, blobs } = await blockOverPayload(payload, entriesPerBlob);
    return landingBlockOf(
      { ...header, endTime: blockSlot * 1000n + 999n },
      order(blobs),
    );
  };

  beforeAll(async () => {
    const url = await openHeldBlocksDatabase();
    admin = new Client({ connectionString: url });
    await admin.connect();
    const database = new URL(url).pathname.slice(1);
    await admin.query(
      `CREATE ROLE ${readerRole} LOGIN PASSWORD 'pw_${suffix}'`,
    );
    await admin.query(`GRANT CONNECT ON DATABASE ${database} TO ${readerRole}`);
    await admin.query(`GRANT USAGE ON SCHEMA public TO ${readerRole}`);
    await admin.query(
      `GRANT SELECT ON committee_blocks, committee_block_blobs TO ${readerRole}`,
    );
    root = await blobRoot();
    memberBlobs = new DaBlobStore(root);
    held = openHeldBlocks(url, memberBlobs);
    const slot = PRUNE_BOUNDARY + 1n;
    one = await cutBlock((await makePayloadFixture(1)).payload, 1_000, slot);
    // Its blobs listed in an order other than their ids', so the manifest's
    // order can only come from the blob list's positions.
    several = await cutBlock(await payloadWithEverySource(), 3, slot, (b) =>
      [...b].sort((x, y) => Buffer.compare(daBlobId(y), daBlobId(x))),
    );
    altered = await cutBlock(
      (await makePayloadFixture(2)).payload,
      1_000,
      slot,
    );
    for (const block of [one, several, altered]) await hold(block);
    const readerUrl = new URL(url);
    readerUrl.username = readerRole;
    readerUrl.password = `pw_${suffix}`;
    reader = await PostgresPublicRetainedDaStore.open({
      databaseUrl: readerUrl.toString(),
      expectedRole: readerRole,
      deploymentFingerprint: FINGERPRINT,
    });
  }, 60_000);

  afterAll(async () => {
    await reader?.close();
    await admin?.query(`DROP OWNED BY ${readerRole}`);
    await admin?.query(`DROP ROLE IF EXISTS ${readerRole}`);
    await admin?.end();
  }, 60_000);

  it("answers a held block's manifest byte for byte as the member does, for one blob and for several", async () => {
    expect(several.blobs.length).toBeGreaterThan(1);
    for (const block of [one, several]) {
      const manifest = await reader.getBlockManifest(block.headerHash);
      const member = await memberManifest(block.headerHash);
      expect(member).toBeDefined();
      expect(Buffer.compare(manifest!, member!)).toBe(0);
      const decoded = decodeDaBlockManifest(manifest!);
      expect(Buffer.from(decoded.header).equals(block.headerBytes)).toBe(true);
      expect(
        decoded.blobs.map((ref) => Buffer.from(ref.blobId).toString("hex")),
      ).toEqual(block.blobs.map((blob) => daBlobId(blob).toString("hex")));
    }
    const unknown = randomBytes(28);
    await expect(reader.getBlockManifest(unknown)).resolves.toBeUndefined();
    await expect(memberManifest(unknown)).resolves.toBeUndefined();
  });

  it("names a blob a held block lists, and neither an unknown blob nor one only in pending/", async () => {
    for (const blob of [...one.blobs, ...several.blobs])
      await expect(reader.isHeldBlob(daBlobId(blob))).resolves.toBe(true);
    const pendingOnly = testBlobsOf([randomBytes(2_048)]);
    await writePending(memberBlobs, pendingOnly);
    await expect(reader.isHeldBlob(pendingOnly[0]!.id)).resolves.toBe(false);
    await expect(reader.isHeldBlob(randomBytes(32))).resolves.toBe(false);
  });

  it("serves a held block's manifest and every blob it lists over libp2p", async () => {
    const { connection } = await servedBy(
      { store: reader, blobs: openPublicRetainedDaBlobs(root) },
      {
        maxStreamsPerPeer: PEER_REQUESTS,
        maxInflightRequests: 16,
        maxInflightRequestsPerPeer: PEER_REQUESTS,
        requestTimeoutMs: REQUEST_LIMIT_MS,
      },
    );
    const response = await requestDaManifest(
      connection,
      FINGERPRINT,
      several.headerHash,
      signal(),
    );
    if (response.status !== "found") throw new Error(response.status);
    expect(
      Buffer.compare(
        response.bytes,
        (await memberManifest(several.headerHash))!,
      ),
    ).toBe(0);
    expect(response.manifest.blobs).toHaveLength(several.blobs.length);
    for (const [position, ref] of response.manifest.blobs.entries()) {
      const blob = await requestDaBlob(
        connection,
        FINGERPRINT,
        ref.blobId,
        signal(),
      );
      if (blob.status !== "found") throw new Error(blob.status);
      expect(daBlobId(blob.blob).equals(ref.blobId)).toBe(true);
      expect(blob.blob.length).toBe(ref.byteLength);
      expect(blob.blob.equals(several.blobs[position]!)).toBe(true);
    }
  });

  it("answers not_found for an unknown header and blob, a blob only in pending/, and a held blob whose file is altered or gone", async () => {
    const { connection } = await servedBy(
      { store: reader, blobs: openPublicRetainedDaBlobs(root) },
      {
        maxStreamsPerPeer: PEER_REQUESTS,
        maxInflightRequests: 16,
        maxInflightRequestsPerPeer: PEER_REQUESTS,
        requestTimeoutMs: REQUEST_LIMIT_MS,
      },
    );
    const blob = (blobId: Uint8Array) =>
      requestDaBlob(connection, FINGERPRINT, blobId, signal());
    const notFound = { status: "not_found" };
    await expect(
      requestDaManifest(connection, FINGERPRINT, randomBytes(28), signal()),
    ).resolves.toEqual(notFound);
    await expect(blob(randomBytes(32))).resolves.toEqual(notFound);
    // On disk and matching its id, but no block lists it.
    const [pendingOnly] = testBlobsOf([randomBytes(2_048)]);
    await writePending(memberBlobs, [pendingOnly!]);
    await expect(memberBlobs.read(pendingOnly!.id)).resolves.toBeDefined();
    await expect(blob(pendingOnly!.id)).resolves.toEqual(notFound);

    const [file] = altered.blobs;
    const id = daBlobId(file!);
    for (const other of [...one.blobs, ...several.blobs])
      expect(daBlobId(other).equals(id)).toBe(false);
    await expect(blob(id)).resolves.toMatchObject({ status: "found" });
    writeFileSync(storePath(root, id), randomBytes(file!.length));
    await expect(blob(id)).resolves.toEqual(notFound);
    rmSync(storePath(root, id));
    await expect(blob(id)).resolves.toEqual(notFound);
  });
});

describe("the public listener's blob protocols under load", () => {
  it("refuses a ninth request from one peer beside eight held ones", async () => {
    let arrived = 0;
    let blobLookups = 0;
    let release!: () => void;
    const gate = new Promise<void>((resolve) => {
      release = resolve;
    });
    const { listener, connection } = await servedBy(
      {
        store: {
          ...nothingRetained.store,
          getBlockManifest: async () => {
            arrived += 1;
            notify();
            await gate;
            return undefined;
          },
          isHeldBlob: async () => {
            blobLookups += 1;
            return false;
          },
        },
        blobs: nothingRetained.blobs,
      },
      {
        maxStreamsPerPeer: PEER_REQUESTS,
        maxInflightRequests: 2 * PEER_REQUESTS,
        maxInflightRequestsPerPeer: 2 * PEER_REQUESTS,
        requestTimeoutMs: REQUEST_LIMIT_MS,
      },
      // A request past the limit is refused at once rather than waiting.
      0,
    );
    const heldRequests = Array.from({ length: PEER_REQUESTS }, () =>
      requestDaManifest(connection, FINGERPRINT, randomBytes(28), signal()),
    );
    await until(() => arrived === PEER_REQUESTS);

    await expect(
      requestDaBlob(connection, FINGERPRINT, randomBytes(32), signal()),
    ).rejects.toThrow();
    expect(blobLookups).toBe(0);

    release();
    await expect(Promise.all(heldRequests)).resolves.toEqual(
      Array.from({ length: PEER_REQUESTS }, () => ({ status: "not_found" })),
    );
    await expect(
      requestDaBlob(connection, FINGERPRINT, randomBytes(32), signal()),
    ).resolves.toEqual({ status: "not_found" });
    expect(blobLookups).toBe(1);
    expect(listener.getActivePeerPermitCountForTest()).toBe(0);
  }, 60_000);
});

describe("the public listener's blob directory", () => {
  it("is refused, by name and without being created, until a committee member has opened it", async () => {
    const base = await mkdtemp(join(inject("tempRoot"), "public-blobs-"));
    const missing = join(base, "missing");
    expect(() => openPublicRetainedDaBlobs(missing)).toThrow(
      `DA_PUBLIC_RETAINED_DA_BLOB_STORE_PATH ${missing} is not a blob directory a committee member has opened`,
    );
    expect(existsSync(missing)).toBe(false);
    // A directory the member has not opened yet: no pending/ in it.
    expect(() => openPublicRetainedDaBlobs(base)).toThrow(base);
    expect(readdirSync(base)).toEqual([]);

    new DaBlobStore(base);
    const blobs = openPublicRetainedDaBlobs(base);
    await expect(blobs.read(randomBytes(32))).resolves.toBeUndefined();
    expect(readdirSync(base)).toEqual(["pending"]);
  });
});
