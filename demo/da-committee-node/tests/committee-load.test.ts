import { once } from "node:events";
import { mkdtemp, rm } from "node:fs/promises";
import { join } from "node:path";
import { setTimeout as delay } from "node:timers/promises";
import { Worker } from "node:worker_threads";

import { computeHash28 } from "@al-ft/midgard-core/codec/hash";
import {
  DA_SEQUENCER_BACKPRESSURE_BLOBS,
  DaBlobGossipTopic,
  decodeDaBlob,
} from "@al-ft/midgard-core/da-blob";
import { buildDaCommitmentV1 } from "@al-ft/midgard-core/da-commitment";
import { identityFromSeedHex } from "@al-ft/midgard-core/da-libp2p-identity";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  type DaBlobClient,
  type DaBlobClientBlock,
  type DaBlobClientProof,
  startDaBlobClient,
} from "@al-ft/midgard-da/blob-client";
import {
  daGossipsubOptions,
  requestDaBlob,
  requestDaManifest,
} from "@al-ft/midgard-da/blob-net";
import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import { computeBinarySha256 } from "@al-ft/midgard-mpf-native";
import { freeLoopbackPort } from "@al-ft/midgard-test-support/free-port";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { gossipsub } from "@libp2p/gossipsub";
import { identify } from "@libp2p/identify";
import type { Connection } from "@libp2p/interface";
import { peerIdFromString } from "@libp2p/peer-id";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p } from "libp2p";
import { build } from "tsup";
import { expect, it } from "vitest";

import { builtCheckWorkerEntry } from "../src/member/check-pool.js";
import { mixedBlocks } from "./helpers/committee-load-block.js";
import type { LoadMember } from "./helpers/committee-load-member.js";
import {
  closeBuilder,
  COMMITMENT,
  startTestBuilder,
} from "./helpers/committee-members.js";
import { blobRoot, closedHeldBlocksDatabase } from "./helpers/held-blocks.js";
import {
  FINGERPRINT,
  untilSubscribed,
} from "./helpers/member-network-waits.js";
import { newPeer } from "./helpers/member-networks.js";

const SIZE = 7;
const THRESHOLD = 5;
const TX_PER_BLOCK = 10_000;
const seed = (index: number) => (index + 100).toString(16).padStart(64, "0");

const readBack = async (connection: Connection, proof: DaBlobClientProof) => {
  const signal = AbortSignal.timeout(30_000);
  const response = await requestDaManifest(
    connection,
    FINGERPRINT,
    Buffer.from(proof.headerHash, "hex"),
    signal,
  );
  if (response.status !== "found")
    throw new Error(`manifest ${response.status}`);
  const blobs = await Promise.all(
    response.manifest.blobs.map(async (ref) => {
      const result = await requestDaBlob(
        connection,
        FINGERPRINT,
        ref.blobId,
        signal,
      );
      if (result.status !== "found") throw new Error(`blob ${result.status}`);
      expect(result.blob.byteLength).toBe(ref.byteLength);
      return result.blob;
    }),
  );
  const commitment = buildDaCommitmentV1({
    headerHash: proof.headerHash,
    deploymentIdentity: COMMITMENT.deploymentIdentity,
    geometry: COMMITMENT.responseGeometry,
    blobs,
  });
  expect(commitment.hash.equals(proof.daCommitment)).toBe(true);
  let transactions = 0;
  for (const blob of blobs) {
    for (const entry of await decodeDaBlob(blob)) {
      if (entry.kind === "transaction") transactions++;
    }
  }
  expect(transactions).toBe(TX_PER_BLOCK);
};

const stopMember = async (worker: Worker) => {
  if (worker.threadId === -1) return;
  const exited = once(worker, "exit");
  worker.postMessage("stop");
  await exited;
};

const runLoad = async (
  client: DaBlobClient,
  blocks: DaBlobClientBlock[],
  redeemerBytes: number,
  unavailable: number,
) => {
  const baseline = client.health().uploadedBlobBytes;
  const recoveries = client.health().recoveryRounds;
  const inflight: Promise<DaBlobClientProof>[] = [];
  const timings: number[] = [];
  let last = 0;
  let peak = 0;
  const backlog: { atMs: number; seals: number; blobs: number }[] = [];
  let peakBlobs = 0;
  const start = performance.now();
  for (const [index, block] of blocks.entries()) {
    // Pace at one full block per second without waiting for older seals.
    // The load includes initial distribution, all outstanding seals and drain.
    const batch = 500;
    for (let offset = 0; offset < TX_PER_BLOCK; offset += batch) {
      const due = start + 1000 * (index + offset / TX_PER_BLOCK);
      if (due > performance.now()) await delay(due - performance.now());
      await client.accept(block.transactions.slice(offset, offset + batch));
      await client.trace(
        block.entries.slice(2 * offset, 2 * (offset + batch)),
        offset + batch === TX_PER_BLOCK,
      );
    }
    await client.mark();
    peakBlobs = Math.max(peakBlobs, client.health().outstandingBlobs);
    const sealed = performance.now();
    // Account for the copy across the commit worker's message port.
    const proof = client.seal(structuredClone(block)).then((result) => {
      last = performance.now();
      timings.push(last - sealed);
      expect(result.headerHash).toBe(
        computeHash28(block.header).toString("hex"),
      );
      expect(result.packedWitnesses.byteLength).toBe(THRESHOLD * 65);
      return result;
    });
    // An earlier seal can reject while this loop still feeds later blocks.
    void proof.catch(() => undefined);
    inflight.push(proof);
    const seals = inflight.length - timings.length;
    peak = Math.max(peak, seals);
    backlog.push({
      atMs: Math.round(performance.now() - start),
      seals,
      blobs: client.health().outstandingBlobs,
    });
  }
  const proofs = await Promise.all(inflight);
  const elapsed = last - start;
  timings.sort((a, b) => a - b);
  const tps = (proofs.length * TX_PER_BLOCK * 1000) / elapsed;
  const percentile = (p: number) =>
    Math.round(timings[Math.ceil(timings.length * p) - 1]!);
  const totalBytes = proofs.reduce(
    (sum, proof) => sum + Number(proof.commitment.payload_byte_length),
    0,
  );
  const uploadBytes = client.health().uploadedBlobBytes - baseline;
  console.info(
    JSON.stringify({
      redeemerBytes,
      members: SIZE,
      unavailable,
      threshold: THRESHOLD,
      blocks: proofs.length,
      transactions: proofs.length * TX_PER_BLOCK,
      elapsedMs: Math.round(elapsed),
      tps,
      totalBytes,
      uploadBytes,
      uploadRatio: uploadBytes / totalBytes,
      sealMs: {
        p50: percentile(0.5),
        p95: percentile(0.95),
        max: percentile(1),
      },
      backlog,
      peakSeals: peak,
      peakBlobs,
      drained: client.health().outstandingBlobs,
      recoveryRounds: client.health().recoveryRounds - recoveries,
    }),
  );
  expect(uploadBytes).toBeGreaterThanOrEqual(totalBytes);
  expect(proofs).toHaveLength(blocks.length);
  expect(client.health().outstandingBlobs).toBe(0);
  if (process.env.MIDGARD_DA_LOAD_BLOCKS !== undefined) {
    expect(peakBlobs).toBeLessThan(DA_SEQUENCER_BACKPRESSURE_BLOBS);
    expect(tps).toBeGreaterThan(5000);
  }
  return proofs;
};

it("collects five signatures from seven members for full blocks and fetches the committed bytes from a signer", async () => {
  const redeemerBytes = process.env.MIDGARD_DA_LOAD_LARGE === "1" ? 1152 : 32;
  const count = Number(process.env.MIDGARD_DA_LOAD_BLOCKS ?? 1);
  if (!Number.isSafeInteger(count) || count < 1)
    throw new Error("expected a positive number of blocks");
  const rpc = await startTestBuilder();
  let blocks: DaBlobClientBlock[];
  try {
    blocks = await mixedBlocks(rpc.rpc, count + 1, TX_PER_BLOCK, redeemerBytes);
  } finally {
    await closeBuilder(rpc);
  }
  const producer = await newPeer();
  const peers = await Promise.all(
    Array.from({ length: SIZE }, async (_, signerIndex) => {
      const { peerId } = await identityFromSeedHex(seed(signerIndex));
      const port = await freeLoopbackPort();
      return {
        peerId,
        signerIndex,
        roles: ["committee" as const],
        multiaddrs: [`/ip4/127.0.0.1/tcp/${port.toString()}/p2p/${peerId}`],
        bootstrap: false,
      };
    }),
  );
  const dir = await mkdtemp(join(process.cwd(), ".committee-load-"));
  const workers: Worker[] = [];
  const node = await createLibp2p({
    privateKey: producer.privateKey,
    transports: [tcp()],
    connectionEncrypters: [noise()],
    streamMuxers: [
      yamux({
        maxInboundStreams: DA_TRANSPORT_LIMITS.maxStreamsPerPeer,
        maxOutboundStreams: DA_TRANSPORT_LIMITS.maxStreamsPerPeer,
        maxMessageSize: DA_TRANSPORT_LIMITS.maxChunkBytes,
      }),
    ],
    services: {
      identify: identify(),
      pubsub: gossipsub(daGossipsubOptions(FINGERPRINT)),
    },
  });
  let client: DaBlobClient | undefined;
  try {
    // Separate event loops for all seven members, each with four compiled
    // check workers, a native builder, its own database and a blob directory.
    await build({
      entry: ["tests/helpers/committee-load-member.ts"],
      format: ["esm"],
      platform: "node",
      target: "node22",
      outDir: dir,
      config: false,
      splitting: false,
      silent: true,
    });
    const binaryPath = join(
      process.cwd(),
      "../midgard-mpf-native/native/target/release/architecture-g-owner",
    );
    const binarySha256 = await computeBinarySha256(binaryPath);
    const keys = await Promise.all(
      peers.map(async ({ signerIndex }) => {
        const options: LoadMember = {
          signerIndex,
          seed: seed(signerIndex),
          database: await closedHeldBlocksDatabase(),
          root: await blobRoot(),
          binaryPath,
          binarySha256,
          checkWorkerEntry: builtCheckWorkerEntry().href,
          peers: [
            ...peers,
            {
              peerId: producer.peerId,
              roles: ["producer"],
              multiaddrs: [],
              bootstrap: false,
            },
          ],
          commitment: COMMITMENT,
          fingerprint: FINGERPRINT,
        };
        const worker = new Worker(join(dir, "committee-load-member.js"), {
          workerData: options,
          execArgv: [],
        });
        workers.push(worker);
        const [key] = await once(worker, "message");
        return String(key);
      }),
    );
    const manifests = new Map<string, Uint8Array>();
    client = await startDaBlobClient({
      node,
      ...COMMITMENT,
      deploymentFingerprint: Buffer.from(FINGERPRINT, "hex"),
      members: peers.map((peer) => ({
        id: peerIdFromString(peer.peerId),
        signerIndex: peer.signerIndex,
        addresses: peer.multiaddrs.map((addr) => multiaddr(addr)),
      })),
      readCommitContext: async () => ({
        committeeVkeysHex: keys.join(""),
        daThreshold: THRESHOLD,
        daParamsOutRef: { txHash: "11".repeat(32), outputIndex: 0 },
        poolOutRef: { txHash: "22".repeat(32), outputIndex: 1 },
        poolStatus: "Bonded",
        poolLovelace: 2n,
        poolFloorLovelace: 1n,
        daBondLovelace: 1n,
      }),
      blobStore: new DaBlobStore(await blobRoot()),
      sealedBlocks: {
        get: async (hash) => manifests.get(Buffer.from(hash).toString("hex")),
        put: async (hash, bytes) => {
          manifests.set(Buffer.from(hash).toString("hex"), bytes);
        },
        unlanded: async () => [],
        named: async () => [],
      },
    });
    await Promise.any(
      peers.map((peer) =>
        untilSubscribed(
          node.services.pubsub,
          DaBlobGossipTopic.blockManifests,
          peer.peerId,
        ),
      ),
    );
    const warm = blocks.shift()!;
    await client.accept(warm.transactions);
    await client.mark();
    await client.trace(warm.entries, true);
    await client.seal(warm);
    const unavailable = process.env.MIDGARD_DA_LOAD_FAILURES === "2" ? 2 : 0;
    if (unavailable) {
      // Take down two connected first hops, exercising dial replacement.
      const ready = new Set(
        client
          .health()
          .firstHopPeers.filter((p) => p.connected)
          .map((p) => p.peerId),
      );
      const toStop = peers
        .filter((p) => ready.has(p.peerId))
        .slice(0, unavailable);
      expect(toStop).toHaveLength(unavailable);
      await Promise.all(toStop.map((p) => stopMember(workers[p.signerIndex]!)));
    }
    const proofs = await runLoad(client, blocks, redeemerBytes, unavailable);
    const last = proofs[proofs.length - 1]!;
    const indexes = new Set(
      Array.from(
        { length: THRESHOLD },
        (_, i) => last.packedWitnesses[i * 65]!,
      ),
    );
    expect(indexes.size).toBe(THRESHOLD);
    const connection = node
      .getConnections()
      .find((c) =>
        peers.some(
          (peer) =>
            peer.peerId === c.remotePeer.toString() &&
            indexes.has(peer.signerIndex),
        ),
      );
    if (connection === undefined) throw new Error("no connected signer");
    await readBack(connection, last);
  } finally {
    await client?.stop();
    await node.stop();
    await Promise.all(workers.map(stopMember));
    await rm(dir, { recursive: true, force: true });
  }
}, 900_000);
