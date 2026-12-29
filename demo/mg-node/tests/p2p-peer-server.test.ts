import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import {
  concatDaBlobs,
  decodeDaBlob,
  encodeDaBlob,
  encodeDaEntryList,
} from "@al-ft/midgard-core/da-blob";
import { daRequestResponseProtocolId } from "@al-ft/midgard-core/da-transport";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { EMPTY_LEDGER_ROOT } from "@al-ft/midgard-fault-proofs/ledger-store";
import { DaBlobRetainedDaSource } from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import {
  createWatcherLedgerSnapshotBootstrap,
  openReplicaLedgerStore,
  watcherLedgerSnapshotPeers,
  WatcherPublicDaLibp2pTransport,
} from "@al-ft/midgard-replica";
import {
  ALICE_ADDR_BYTES,
  buildTestBlock,
  queuedFrom,
} from "@al-ft/midgard-replica/tests/test-block-builder";
import * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import { startMgNodeRuntime } from "../src/runtime.js";
import {
  HUB_ORACLE_POLICY_ID,
  makeOutRef,
  MutableTestChainSource,
} from "./support/chain-fixture.js";

describe("mg-node libp2p peer server (#1004)", () => {
  it("serves ordered DA blobs and ledger snapshots over TCP+Noise+Yamux to peer replicas", async () => {
    const depTx = "d1".repeat(32);
    const depRef = makeOutRef(depTx, 0);
    const original = await buildTestBlock({
      prevHeaderHash: SDK.GENESIS_HEADER_HASH,
      preLedger: new Map(),
      endTime: 10_000n,
      actions: [
        {
          kind: "deposit",
          outRef: depRef,
          txHashHex: depTx,
          outputIndex: 0,
          addressBytes: ALICE_ADDR_BYTES,
        },
      ],
    });

    // Separate the deposit, trace and event index into individual blobs.
    const entries = await decodeDaBlob(original.payloadEnvelopeCbor);
    expect(entries.length).toBeGreaterThan(1);
    const b1 = {
      ...original,
      payloadEnvelopeCbor: concatDaBlobs(
        await Promise.all(
          entries.map((entry) => encodeDaBlob(encodeDaEntryList([entry]))),
        ),
      ),
    };
    const chain = new MutableTestChainSource();
    chain.addBlock(b1);
    chain.setCanonical({
      tipHeight: 100,
      tipSlot: 1_000,
      confirmed: {
        headerHash: SDK.GENESIS_HEADER_HASH,
        utxosRoot: EMPTY_LEDGER_ROOT,
        endTimeMs: 0n,
        isFinal: true,
      },
      queue: [queuedFrom(b1, "safe", 950, 95)],
    });

    const dir = mkdtempSync(join(tmpdir(), "mg-node-p2p-"));
    const runtime = await startMgNodeRuntime({
      dataDir: join(dir, "node"),
      source: chain.source(),
      protocolInfo: {
        hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        network: "Preprod",
        protocolParams: async () => ({
          l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
          minFeeA: 0n,
          minFeeB: 0n,
        }),
        maxSubmitTxCborBytes: MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
      },
      p2p: {
        deploymentFingerprint: HUB_ORACLE_POLICY_ID,
        listenMultiaddrs: ["/ip4/127.0.0.1/tcp/0"],
      },
    });
    const peerClient = new WatcherPublicDaLibp2pTransport();
    const targetLedger = openReplicaLedgerStore({
      path: join(dir, "peer-ledger.sqlite"),
    });

    try {
      expect((await runtime.sync()).status).toBe("synced");
      await peerClient.start();

      const expectedPayloadBytes = b1.payloadEnvelopeCbor;
      const peer = {
        identity: "local-mg-node",
        peerId: runtime.peerServer!.peerId,
        multiaddr: runtime.peerServer!.multiaddrs[0]!,
      };
      const admission = {
        watcherConfig: { targetNetwork: "Preprod", da: { peers: [peer] } },
        deploymentIdentity: {
          network: "Preprod",
          hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        },
      };

      const source = new DaBlobRetainedDaSource({
        deploymentFingerprint: HUB_ORACLE_POLICY_ID,
        peers: [peer],
        transport: {
          request: async ({ protocol, payload, timeoutMs, signal }) =>
            peerClient.request({
              peerIdentity: peer.identity,
              peerId: peer.peerId,
              multiaddr: peer.multiaddr,
              protocol,
              protocolId: daRequestResponseProtocolId(
                HUB_ORACLE_POLICY_ID,
                protocol,
              ),
              requestCbor: payload,
              timeoutMs,
              signal,
              admission,
            }),
        },
      });
      const fetched = await source.fetchPayloadByHeaderHash(b1.headerHash);
      expect(
        fetched.ok && fetched.payloadEnvelopeCbor.equals(expectedPayloadBytes),
      ).toBe(true);
      const missing = await source.fetchPayloadByHeaderHash("03".repeat(28));
      expect(missing).toMatchObject({
        ok: false,
        attempts: [{ protocol: "manifest-by-header", status: "not_found" }],
      });

      const snapshotPeers = watcherLedgerSnapshotPeers({
        transport: peerClient,
        peers: [peer],
        deploymentFingerprint: HUB_ORACLE_POLICY_ID,
        timeoutMs: 10_000,
        signal: AbortSignal.timeout(10_000),
        admission,
      });
      const bootstrap = createWatcherLedgerSnapshotBootstrap({
        store: targetLedger.store,
        packageName: "mg-node-test",
      });
      expect(await bootstrap(snapshotPeers, b1.header.utxosRoot)).toBe(true);
      const bootstrapped = await targetLedger.store.at(b1.header.utxosRoot);
      const depEntry = (await bootstrapped.read([depRef])).get(
        depRef.toString("hex"),
      );
      expect(
        depEntry?.output !== undefined &&
          Buffer.from(depEntry.output).equals(
            b1.postLedger.get(depRef.toString("hex"))!,
          ),
      ).toBe(true);
    } finally {
      await targetLedger.close();
      await peerClient.stop();
      await runtime.close();
      rmSync(dir, { recursive: true, force: true });
    }
  });
});
