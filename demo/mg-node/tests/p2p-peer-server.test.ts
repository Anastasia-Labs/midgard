import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core/codec";
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import {
  computeDaSha256Hash,
  DA_TRANSPORT_LIMITS,
  daDeploymentFingerprintFromHex,
  DaRequestResponseProtocol,
  daRequestResponseProtocolId,
  decodeDaPayloadByHeaderResponseCbor,
  encodeDaPayloadByHeaderRequestCbor,
} from "@al-ft/midgard-core/da-transport";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { EMPTY_LEDGER_ROOT } from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  createWatcherLedgerSnapshotBootstrap,
  openReplicaLedgerStore,
  watcherLedgerSnapshotPeers,
  WatcherPublicDaLibp2pTransport,
} from "@al-ft/midgard-replica";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { describe, expect, it } from "vitest";

import { startMgNodeRuntime } from "../src/runtime.js";
import {
  ALICE_ADDR_BYTES,
  buildTestBlock,
  HUB_ORACLE_POLICY_ID,
  MutableTestChainSource,
  queuedFrom,
} from "./support/chain-fixture.js";

describe("mg-node libp2p peer server (#1004)", () => {
  it("serves retained DA payloads and ledger snapshots over TCP+Noise+Yamux to peer replicas", async () => {
    const depTx = "d1".repeat(32);
    const depRef = encodeMidgardSpendInputItem({
      txId: Buffer.from(depTx, "hex"),
      outputIndex: 0,
    });
    const b1 = await buildTestBlock({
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
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      protocolInfo: {
        hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        network: "Preprod",
        minFeeA: 0n,
        minFeeB: 0n,
        maxSubmitTxCborBytes: MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
        currentSlot: () => 1_000n,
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

      const expectedPayloadBytes = SDKDa.encodeDaPayload(b1.payload);
      const expectedPayloadSha256 = computeDaSha256Hash(expectedPayloadBytes);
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

      const respBytes = await peerClient.request({
        peerIdentity: peer.identity,
        peerId: peer.peerId,
        multiaddr: peer.multiaddr,
        protocol: DaRequestResponseProtocol.payloadByHeader,
        protocolId: daRequestResponseProtocolId(
          HUB_ORACLE_POLICY_ID,
          DaRequestResponseProtocol.payloadByHeader,
        ),
        requestCbor: encodeDaPayloadByHeaderRequestCbor({
          deploymentFingerprint:
            daDeploymentFingerprintFromHex(HUB_ORACLE_POLICY_ID),
          headerHash: Buffer.from(b1.headerHash, "hex"),
          acceptedPayloadHashes: [expectedPayloadSha256],
          maxInlineBytes: DA_TRANSPORT_LIMITS.maxInlineResponseBytes,
        }),
        timeoutMs: 10_000,
        signal: AbortSignal.timeout(10_000),
        admission,
      });
      const decodedResp = decodeDaPayloadByHeaderResponseCbor(respBytes);
      expect(decodedResp.status).toBe("found_inline");
      expect(decodedResp.payloadBytes?.equals(expectedPayloadBytes)).toBe(true);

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
