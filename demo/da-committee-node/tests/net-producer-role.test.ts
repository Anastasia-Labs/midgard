import { peerIdFromSeedHexSync } from "@al-ft/midgard-core/da-libp2p-identity";
import { generateDaLibp2pRuntimeManifest } from "mg-sequencer/da/libp2p-runtime-manifest";
import {
  COMMITTEE_KEY,
  DA_VKEY,
  PRODUCER_KEY,
  PUBLIC_RETAINED_DA_KEY,
  writeFinalizedDeploymentInfo,
} from "mg-sequencer/tests/da-libp2p-runtime-manifest.write-finalized-deployment-info";
import { describe, expect, it } from "vitest";

import { libp2pDaTransportConfig } from "../src/config.libp2p-da-transport-config.js";
import { DaPeerRegistry } from "../src/da/libp2p/DaPeerRegistry.js";

const ADMITTED_PEER_ID = peerIdFromSeedHexSync(`${"00".repeat(31)}05`);
const OTHER_PEER_ID = peerIdFromSeedHexSync(`${"00".repeat(31)}06`);

const committeeManifest = async () =>
  generateDaLibp2pRuntimeManifest({
    target: "committee",
    profile: "host",
    contractDeploymentInfoPath: (await writeFinalizedDeploymentInfo()).path,
    network: "Preprod",
    producerPrivateKeySource: PRODUCER_KEY,
    publicRetainedDaPrivateKeySource: PUBLIC_RETAINED_DA_KEY,
    localSignerIndex: 0,
    threshold: 1,
    committeeMembers: [
      {
        signerIndex: 0,
        daVkey: DA_VKEY,
        libp2pPrivateKeySource: COMMITTEE_KEY,
        roles: ["committee", "retrieval"],
      },
    ],
    admittedProducerMultiaddrs: [
      `/ip4/127.0.0.1/tcp/4100/p2p/${ADMITTED_PEER_ID}`,
    ],
  });

const producers = (
  manifest: Awaited<ReturnType<typeof committeeManifest>>,
): readonly string[] =>
  DaPeerRegistry.fromConfig(
    libp2pDaTransportConfig({
      env: {},
      runtimeManifest: manifest,
      deploymentFingerprint: manifest.deployment.fingerprint,
    }),
  )
    .peersForRole("producer")
    .map((entry) => entry.peerId);

describe("a member's producers", () => {
  it("are the stack's producer and each admitted producer, never another bootstrap peer", async () => {
    const manifest = await committeeManifest();
    const topology = manifest.runtime_topology;
    if (topology.target !== "committee") throw new Error("committee target");
    expect(topology.admitted_producer_peer_ids).toEqual([ADMITTED_PEER_ID]);
    expect([...producers(manifest)].sort()).toEqual(
      [topology.producer_peer_id, ADMITTED_PEER_ID].sort(),
    );

    // A bootstrap address added for another reason gains no producer role.
    const transport = manifest.da_transport;
    const withExtraBootstrap = {
      ...manifest,
      da_transport: {
        ...transport,
        bootstrap_multiaddrs: [
          ...transport.bootstrap_multiaddrs,
          `/ip4/127.0.0.1/tcp/4101/p2p/${OTHER_PEER_ID}`,
        ],
      },
    };
    expect(producers(withExtraBootstrap)).not.toContain(OTHER_PEER_ID);
    expect(producers(withExtraBootstrap)).toHaveLength(2);
  });
});
