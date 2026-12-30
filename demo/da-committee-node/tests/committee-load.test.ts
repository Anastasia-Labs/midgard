import { once } from "node:events";
import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { createRequire } from "node:module";
import { join } from "node:path";
import { Worker } from "node:worker_threads";

import { DaBlobGossipTopic, decodeDaBlob } from "@al-ft/midgard-core/da-blob";
import { buildDaCommitmentV1 } from "@al-ft/midgard-core/da-commitment";
import { identityFromSeedHex } from "@al-ft/midgard-core/da-libp2p-identity";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  type DaBlobClient,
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
import { expect, it } from "vitest";

import { builtCheckWorkerEntry } from "../src/member/check-pool.js";
import { prepareMixedBlocks } from "./helpers/committee-load-block.js";
import {
  loadCount,
  runLoad,
  SIZE,
  THRESHOLD,
  TX_PER_BLOCK,
} from "./helpers/committee-load-feed.js";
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

const count = loadCount("MIDGARD_DA_LOAD_BLOCKS", 1);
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

it(
  "collects five signatures from seven members for full blocks and fetches the committed bytes from a signer",
  async () => {
    const redeemerBytes = process.env.MIDGARD_DA_LOAD_LARGE === "1" ? 1152 : 32;
    const rpc = await startTestBuilder();
    let read;
    try {
      read = await prepareMixedBlocks(
        await blobRoot(),
        rpc.rpc,
        count + 1,
        TX_PER_BLOCK,
        redeemerBytes,
      );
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
    // Build beneath the package for worker dependency resolution. Keep
    // the temporary bundle outside the source files tracked by contrib.
    await mkdir("run", { recursive: true });
    const dir = await mkdtemp(join(process.cwd(), "run", "committee-load-"));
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
      // Bundle directly with esbuild (resolved via tsup) instead of invoking
      // tsup's full CLI/config pipeline on every test run.
      const pkgRequire = createRequire(import.meta.url);
      const tsupRequire = createRequire(
        pkgRequire.resolve("tsup/package.json"),
      );
      const esbuild = tsupRequire("esbuild") as {
        build: (options: Record<string, unknown>) => Promise<unknown>;
      };
      await esbuild.build({
        entryPoints: ["tests/helpers/committee-load-member.ts"],
        bundle: true,
        packages: "external",
        format: "esm",
        platform: "node",
        target: "node24",
        outfile: join(dir, "committee-load-member.js"),
        logLevel: "silent",
      });
      const binaryPath = join(
        process.cwd(),
        "../midgard-mpf-native/native/target/release/architecture-g-owner",
      );
      const binarySha256 = await computeBinarySha256(binaryPath);
      const seats = await Promise.all(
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
          return options;
        }),
      );
      const start = async (options: LoadMember) => {
        const worker = new Worker(join(dir, "committee-load-member.js"), {
          workerData: options,
          execArgv: [],
        });
        workers[options.signerIndex] = worker;
        const [key] = await once(worker, "message");
        return String(key);
      };
      const keys = await Promise.all(seats.map(start));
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
      const warm = await read(0);
      await client.accept(warm.transactions);
      await client.mark();
      await client.trace(warm.entries, true);
      await client.seal(warm);
      const unavailable = process.env.MIDGARD_DA_LOAD_FAILURES === "2" ? 2 : 0;
      // Stop connected first hops so the producer must replace them.
      const ready = new Set(
        client
          .health()
          .firstHopPeers.filter((p) => p.connected)
          .map((p) => p.peerId),
      );
      const stopped = peers
        .filter((p) => ready.has(p.peerId))
        .slice(0, unavailable);
      expect(stopped).toHaveLength(unavailable);
      await Promise.all(
        stopped.map((p) => stopMember(workers[p.signerIndex]!)),
      );
      const restart = () =>
        Promise.all(
          stopped.map(async ({ signerIndex: i }) => {
            expect(await start(seats[i]!)).toBe(keys[i]);
            return async (proofs: readonly DaBlobClientProof[]) => {
              const worker = workers[i]!;
              const answer = once(worker, "message", {
                signal: AbortSignal.timeout(120_000),
              });
              worker.postMessage(
                proofs.map(({ headerHash, daCommitment }) => ({
                  headerHash,
                  daCommitment,
                })),
              );
              const [downloaded] = await answer;
              return Number(downloaded);
            };
          }),
        );
      await runLoad({
        client,
        read,
        count,
        redeemerBytes,
        unavailable,
        restart,
        readBack: async (last) => {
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
        },
      });
    } finally {
      await client?.stop();
      await node.stop();
      await Promise.all(workers.map(stopMember));
      await rm(dir, { recursive: true, force: true });
    }
  },
  Math.max(900_000, (count + 1) * 30_000),
);
