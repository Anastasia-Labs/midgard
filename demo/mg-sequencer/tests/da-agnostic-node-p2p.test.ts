/**
 * Verifies that `mg-sequencer`'s non-DA libp2p networking works identically
 * when no `committee-v1` DA runtime manifest (`MIDGARD_DEPLOYMENT_MANIFEST_PATH`)
 * is configured (e.g. `celestia-v1`):
 * - inbound & outbound L2 peer mempool gossip streams (`l2-peer/txs/v1`),
 * - soft-confirmation GossipSub publishing (`soft-feed/v1`),
 * - `ledger-snapshot` serving AND fetching via `configuredLedgerSnapshotPeers`,
 * - ephemeral libp2p identity fallback and fail-closed `P2P_*` validation.
 */
import { generateKeyPairSync, sign } from "node:crypto";

import { computeHash28 } from "@al-ft/midgard-core/codec";
import { peerIdFromSeedHexSync } from "@al-ft/midgard-core/da-libp2p-identity";
import {
  DaRequestResponseProtocol,
  daRequestResponseProtocolId,
  fetchDaLedgerSnapshot,
} from "@al-ft/midgard-core/da-transport";
import {
  decodeSoftFeedBatchCbor,
  SOFT_FEED_MAX_MESSAGE_BYTES,
  softFeedGossipTopic,
  type SoftFeedSigner,
  verifySoftFeedBatch,
} from "@al-ft/midgard-core/soft-feed";
import {
  createLedgerStore,
  createMemoryLedgerStorage,
  EMPTY_LEDGER_ROOT,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { gossipsub, StrictSign } from "@libp2p/gossipsub";
import { identify } from "@libp2p/identify";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { Effect } from "effect";
import { createLibp2p } from "libp2p";
import { describe, expect, it, onTestFinished } from "vitest";

import { startDaLibp2pRetainedPayloadServerFromEnv } from "../src/da/libp2p-producer.create-da-libp2p-producer-transport.js";
import { closeDaLibp2pPublicationTransport } from "../src/da/libp2p-producer.publication-transport.js";
import { createL2PeerStreamHandlers } from "../src/l2-peer/libp2p-handlers.js";
import { createL2PeerLibp2pClient } from "../src/l2-peer/libp2p-transport.js";
import { l2PeerTxsProtocolId } from "../src/l2-peer/protocol.js";
import {
  parseOptionalP2pPrivateKeySource,
  parseP2pMultiaddrList,
} from "../src/services/config.p2p.js";
import { configuredLedgerSnapshotPeers } from "../src/services/ledger-snapshot-peers.js";
import { createSoftFeedPublisher } from "../src/soft-feed/publisher.js";
import { simDigest } from "./helpers/landed-blocks-sim.universe.js";
import { makeOutRefCbor } from "./midgard-output-helpers.js";

const POLICY_ID = "7a".repeat(28);
const SERVER_SEED_HEX = "11".repeat(32);
const CLIENT_SEED_HEX = "22".repeat(32);

const makeOperatorSigner = (): Readonly<{
  signer: SoftFeedSigner;
  operatorKeyHash: string;
}> => {
  const { publicKey, privateKey } = generateKeyPairSync("ed25519");
  const spki = publicKey.export({ format: "der", type: "spki" });
  const rawPub = Buffer.from(spki.subarray(spki.length - 32));
  return {
    operatorKeyHash: computeHash28(rawPub).toString("hex"),
    signer: {
      verificationKeyHex: rawPub.toString("hex"),
      sign: (msg) => Buffer.from(sign(null, msg, privateKey)).toString("hex"),
    },
  };
};

describe("DA-agnostic sequencer libp2p host (celestia-v1 / no DA manifest)", () => {
  it("serves inbound L2 peer gossip, publishes soft-feed GossipSub, and serves+fetches ledger snapshots without MIDGARD_DEPLOYMENT_MANIFEST_PATH", async () => {
    // Prepare a real ledger snapshot in memory.
    const store = createLedgerStore(createMemoryLedgerStorage());
    const entries = Array.from({ length: 12 }, (_, index) => ({
      outRef: makeOutRefCbor(
        simDigest(`celestia-p2p-snap:${index.toString()}`),
        index % 2,
      ),
      output: makeOutput(BigInt(2_000_000 + index)),
    }));
    const ledger = await (
      await store.at(EMPTY_LEDGER_ROOT)
    ).apply(entries.map((entry) => ({ type: "insert" as const, ...entry })));
    await store.persist(ledger);

    // Track inbound L2 peer gossip requests.
    const receivedFrames: Uint8Array[] = [];
    const l2Handlers = createL2PeerStreamHandlers({
      deploymentPolicyIdHex: POLICY_ID,
      handleTxsFrame: async (frame) => {
        receivedFrames.push(Buffer.from(frame));
        return Buffer.from("l2-peer-ok", "utf8");
      },
      handleInventoryFrame: async () => Buffer.from("inv-ok", "utf8"),
    });

    const softTopic = softFeedGossipTopic(POLICY_ID);
    const server = await startDaLibp2pRetainedPayloadServerFromEnv({
      deploymentFingerprint: POLICY_ID,
      readBlob: async () => undefined,
      retrieveByHeaderHash: async () => undefined,
      ledgerEntries: async (utxosRoot, after) =>
        (await store.at(utxosRoot)).entries(
          after === undefined ? {} : { after },
        ),
      extraRequestHandlers: l2Handlers,
      extraAllowedTopics: [softTopic],
      env: {
        P2P_LISTEN_MULTIADDRS: "/ip4/127.0.0.1/tcp/0",
        P2P_PRIVATE_KEY_SOURCE: `seed:${SERVER_SEED_HEX}`,
      },
    });
    onTestFinished(async () => {
      await server.close?.();
      await closeDaLibp2pPublicationTransport();
    });

    expect(server.configured).toBe(true);
    expect(server.ephemeralIdentity).toBe(false);
    expect(server.localPeerId).toBe(peerIdFromSeedHexSync(SERVER_SEED_HEX));
    expect(server.transport).toBeDefined();
    const serverAddr = server.listenMultiaddrs?.[0];
    expect(serverAddr).toMatch(
      new RegExp(`^/ip4/127\\.0\\.0\\.1/tcp/\\d+/p2p/${server.localPeerId}$`),
    );

    // 1. Inbound L2 peer gossip over real libp2p Noise+Yamux stream.
    const l2Client = await createL2PeerLibp2pClient();
    onTestFinished(() => l2Client.close());
    const reply = await l2Client.request(
      serverAddr!,
      l2PeerTxsProtocolId(POLICY_ID),
      Buffer.from("peer-gossip-frame", "utf8"),
      5_000,
    );
    expect(Buffer.from(reply).toString("utf8")).toBe("l2-peer-ok");
    expect(receivedFrames).toHaveLength(1);
    expect(Buffer.from(receivedFrames[0]!).toString("utf8")).toBe(
      "peer-gossip-frame",
    );
    // Committee retained-payload protocols are not mounted on a non-manifest host.
    await expect(
      l2Client.request(
        serverAddr!,
        daRequestResponseProtocolId(
          POLICY_ID,
          DaRequestResponseProtocol.manifestByHeader,
        ),
        Buffer.from([0xa0]),
        5_000,
      ),
    ).rejects.toThrow();

    // 2. Soft-confirmation GossipSub feed over the exact same libp2p host.
    const { signer, operatorKeyHash } = makeOperatorSigner();
    const subscriber = await createLibp2p({
      addresses: { listen: [] },
      transports: [tcp()],
      connectionEncrypters: [noise()],
      streamMuxers: [yamux()],
      services: {
        identify: identify(),
        pubsub: gossipsub({
          globalSignaturePolicy: StrictSign,
          allowPublishToZeroTopicPeers: true,
          allowedTopics: new Set([softTopic]),
          maxInboundDataLength: SOFT_FEED_MAX_MESSAGE_BYTES,
        }),
      },
    });
    onTestFinished(() => subscriber.stop());
    const receivedSoftFeed: Uint8Array[] = [];
    subscriber.services.pubsub.addEventListener("message", (event) => {
      if (event.detail.topic === softTopic) {
        receivedSoftFeed.push(event.detail.data);
      }
    });
    subscriber.services.pubsub.subscribe(softTopic);
    await subscriber.dial(multiaddr(serverAddr!));

    const publisher = createSoftFeedPublisher({
      hubOraclePolicyId: POLICY_ID,
      signer,
      flushIntervalMs: 20,
      publish: (topic, payload) => server.transport!.publish(topic, payload),
    });
    onTestFinished(() => publisher.close());

    // Wait briefly for GossipSub subscription propagation, then enqueue & flush.
    const parentHash = "33".repeat(28);
    await new Promise((resolve) => setTimeout(resolve, 250));
    publisher.enqueue(parentHash, {
      txId: Buffer.alloc(32, 0xaa),
      txCbor: Buffer.from([0xa1, 0x00, 0x80]),
      spentOutRefs: [Buffer.alloc(38, 0xbb)],
      producedOutputs: [
        { outRef: Buffer.alloc(38, 0xcc), outputCbor: Buffer.from([0xa0]) },
      ],
    });
    await publisher.flush();
    await new Promise<void>((resolve, reject) => {
      const deadline = Date.now() + 5_000;
      const poll = () => {
        if (receivedSoftFeed.length > 0) return resolve();
        if (Date.now() > deadline) {
          return reject(new Error("timed out waiting for soft-feed batch"));
        }
        setTimeout(poll, 25);
      };
      poll();
    });
    const batch = decodeSoftFeedBatchCbor(receivedSoftFeed[0]!);
    expect(verifySoftFeedBatch(batch, POLICY_ID)).toBe(operatorKeyHash);
    expect(batch.parentHeaderHash.toString("hex")).toBe(parentHash);
    expect(batch.txs).toHaveLength(1);

    // 3. `ledger-snapshot` fetch via `configuredLedgerSnapshotPeers` with NO DA manifest.
    const peerSource = await Effect.runPromise(
      configuredLedgerSnapshotPeers(
        {
          LEDGER_SNAPSHOT_PEERS: [
            { peerId: server.localPeerId!, multiaddr: serverAddr! },
          ],
        },
        {
          deploymentFingerprint: POLICY_ID,
          env: { P2P_PRIVATE_KEY_SOURCE: `seed:${CLIENT_SEED_HEX}` },
        },
      ),
    );
    expect(peerSource.deploymentFingerprint).toBe(POLICY_ID);
    expect(peerSource.peers).toHaveLength(1);

    const fetched: { outRef: string; output: string }[] = [];
    const snapshotSignal = new AbortController().signal;
    for await (const entry of fetchDaLedgerSnapshot({
      peerIdentity: peerSource.peers[0]!.identity,
      deploymentFingerprint: peerSource.deploymentFingerprint,
      utxosRoot: ledger.root,
      signal: snapshotSignal,
      request: (requestCbor) =>
        peerSource.peers[0]!.request(requestCbor, snapshotSignal),
    })) {
      fetched.push({
        outRef: entry.outRef.toString("hex"),
        output: entry.output.toString("hex"),
      });
    }
    const sortPairs = (rows: readonly { outRef: string; output: string }[]) =>
      [...rows].sort((a, b) => (a.outRef < b.outRef ? -1 : 1));
    expect(sortPairs(fetched)).toEqual(
      sortPairs(
        entries.map((entry) => ({
          outRef: entry.outRef.toString("hex"),
          output: entry.output.toString("hex"),
        })),
      ),
    );
  }, 20_000);

  it("falls back to an ephemeral libp2p identity when no key env is set and fails closed on invalid P2P_* config", async () => {
    const server = await startDaLibp2pRetainedPayloadServerFromEnv({
      deploymentFingerprint: POLICY_ID,
      readBlob: async () => undefined,
      retrieveByHeaderHash: async () => undefined,
      env: { P2P_LISTEN_MULTIADDRS: "/ip4/127.0.0.1/tcp/0" },
    });
    onTestFinished(() => server.close?.());
    expect(server.configured).toBe(true);
    expect(server.ephemeralIdentity).toBe(true);
    expect(server.localPeerId).toBeTruthy();
    expect(server.listenMultiaddrs?.[0]).toContain(
      `/p2p/${server.localPeerId}`,
    );

    // Without either DA manifest or deploymentFingerprint, stays unconfigured.
    expect(
      await startDaLibp2pRetainedPayloadServerFromEnv({
        readBlob: async () => undefined,
        retrieveByHeaderHash: async () => undefined,
        env: {},
      }),
    ).toEqual({
      configured: false,
      reason: "no libp2p DA manifest configured",
    });

    // Rejects mismatched announce peerId.
    const otherPeerId = peerIdFromSeedHexSync(CLIENT_SEED_HEX);
    await expect(
      startDaLibp2pRetainedPayloadServerFromEnv({
        deploymentFingerprint: POLICY_ID,
        readBlob: async () => undefined,
        retrieveByHeaderHash: async () => undefined,
        env: {
          P2P_LISTEN_MULTIADDRS: "/ip4/127.0.0.1/tcp/0",
          P2P_PRIVATE_KEY_SOURCE: `seed:${SERVER_SEED_HEX}`,
          P2P_ANNOUNCE_MULTIADDRS: `/ip4/127.0.0.1/tcp/39002/p2p/${otherPeerId}`,
        },
      }),
    ).rejects.toThrow(/peer id does not match local peer id/u);

    expect(() =>
      parseP2pMultiaddrList("P2P_LISTEN_MULTIADDRS", "https://example.com"),
    ).toThrow(/not URLs/u);
    expect(() =>
      parseP2pMultiaddrList(
        "P2P_LISTEN_MULTIADDRS",
        "/ip4/127.0.0.1/tcp/39002,,",
      ),
    ).toThrow(/empty entries/u);
    expect(() => parseOptionalP2pPrivateKeySource("bad:value")).toThrow(
      /must use seed:, hex:, or file:/u,
    );
  });
});
