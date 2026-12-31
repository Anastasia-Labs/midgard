import { readFile, writeFile } from "node:fs/promises";
import { join } from "node:path";

import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import { DEPLOYMENT_MANIFEST_L1_FINALITY } from "@al-ft/midgard-core/deployment-manifest-identity";
import { describe, expect, it } from "vitest";

import { LIBP2P_DA_MIN_RETENTION_DAYS } from "../src/config.committee-config.js";
import { loadCommitteeConfig } from "../src/config.load-committee-config.js";
import { parseMidgardNodeDeploymentInfo } from "../src/l1/deployment.parse-midgard-node-deployment-info.js";
import { tempDir } from "./helpers.js";
import {
  DEPLOYMENT_HUB_ORACLE_POLICY_ID,
  LIBP2P_PEER_ID_A,
  LIBP2P_PEER_ID_B,
  LIBP2P_PRIVATE_KEY_SOURCE,
  libp2pConfigEnv,
  libp2pManifest,
  writeConfigFiles,
  writeMinimalDeploymentInfo,
} from "./helpers/committee-config-files.js";
import { readDaDeploymentFixture } from "./helpers/deployment-fixture.js";

describe("loadCommitteeConfig", () => {
  it("parses only the exact V1 manifest and consensus-profile pairing", async () => {
    const dir = await tempDir();
    const manifest = libp2pManifest("01".repeat(32));
    const { manifestPath, deploymentInfoPath } = await writeConfigFiles(
      dir,
      manifest,
    );
    const canonicalManifest = await readDaDeploymentFixture();
    const canonicalContracts = canonicalManifest.contracts as Record<
      string,
      Record<string, unknown>
    >;
    const canonicalCategories = (
      canonicalContracts.fraudProofCatalogueMint!.fraudProofCatalogue as Record<
        string,
        Record<string, unknown>
      >
    ).categories!;
    expect(canonicalCategories).toMatchObject({
      zeroInput: {
        categoryId: "00000005",
        scriptHash: canonicalContracts.fraudProofZeroInput!.scriptHash,
      },
    });
    // The 900 s profile excludes the execution dispute (00000006).
    expect(canonicalCategories).not.toHaveProperty("validationTraceDispute");
    await writeFile(deploymentInfoPath, JSON.stringify(canonicalManifest));
    await expect(
      loadCommitteeConfig(libp2pConfigEnv(manifestPath, deploymentInfoPath)),
    ).resolves.toBeDefined();

    await writeFile(
      deploymentInfoPath,
      JSON.stringify({
        ...canonicalManifest,
        schemaVersion: "unsupported-deployment-manifest",
      }),
    );
    await expect(
      loadCommitteeConfig(libp2pConfigEnv(manifestPath, deploymentInfoPath)),
    ).rejects.toThrow(/schemaVersion must be/u);
  });

  it("loads deployment files and DA params from the manifest", async () => {
    const dir = await tempDir();
    const member = "01".repeat(32);
    const manifest = libp2pManifest(member);
    const manifestPath = join(dir, "manifest.json");
    const deploymentInfoPath = join(dir, "deployment.json");
    await writeFile(manifestPath, JSON.stringify(manifest));
    await writeMinimalDeploymentInfo(deploymentInfoPath);
    const config = await loadCommitteeConfig({
      ...libp2pConfigEnv(manifestPath, deploymentInfoPath),
      DA_SIGNER_INDEX: "0",
      DA_SIGNER_KEY_SOURCE: "hex:" + "00".repeat(32),
    });
    expect(config.network).toBe("Preprod");
    expect(config.daTransport.kind).toBe("libp2p");
    expect(config.daParams.committeeHex).toBe(member);
    expect(config.daParams.threshold).toBe(1);
  });

  it("takes committee finality from the verified deployment release depth", async () => {
    const dir = await tempDir();
    const manifest = libp2pManifest("01".repeat(32));
    const { manifestPath, deploymentInfoPath } = await writeConfigFiles(
      dir,
      manifest,
    );
    const base = libp2pConfigEnv(manifestPath, deploymentInfoPath);

    await expect(loadCommitteeConfig(base)).resolves.toMatchObject({
      finalityDepth: DEPLOYMENT_MANIFEST_L1_FINALITY.confirmationDepth,
    });
  });

  it("parses libp2p DA transport manifests without HTTP endpoint config", async () => {
    const dir = await tempDir();
    const member = "01".repeat(32);
    const manifest = libp2pManifest(member);
    const { manifestPath, deploymentInfoPath } = await writeConfigFiles(
      dir,
      manifest,
    );

    const config = await loadCommitteeConfig(
      libp2pConfigEnv(manifestPath, deploymentInfoPath),
    );

    expect(config.network).toBe("Preprod");
    expect(config.deploymentFingerprint).toBe(DEPLOYMENT_HUB_ORACLE_POLICY_ID);
    expect(config.libp2pPrivateKeySource).toBe(LIBP2P_PRIVATE_KEY_SOURCE);
    expect(config.daTransport.kind).toBe("libp2p");
    if (config.daTransport.kind !== "libp2p") {
      throw new Error("expected libp2p DA transport config");
    }
    expect(config.daTransport).toMatchObject({
      deploymentFingerprint: DEPLOYMENT_HUB_ORACLE_POLICY_ID,
      threshold: 1,
      listenMultiaddrs: ["/ip4/0.0.0.0/tcp/0"],
      announceMultiaddrs: [
        `/dns4/da-a.example/tcp/4001/p2p/${LIBP2P_PEER_ID_A}`,
      ],
      bootstrapMultiaddrs: [
        `/dns4/bootstrap.example/tcp/4001/p2p/${LIBP2P_PEER_ID_B}`,
      ],
      gossip: {
        maxGossipMessageBytes: DA_TRANSPORT_LIMITS.maxGossipMessageBytes,
      },
      limits: {
        maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
        maxInlineResponseBytes: DA_TRANSPORT_LIMITS.maxInlineResponseBytes,
        maxChunkBytes: DA_TRANSPORT_LIMITS.maxChunkBytes,
        maxStreamsPerPeer: DA_TRANSPORT_LIMITS.maxStreamsPerPeer,
        requestTimeoutMs: DA_TRANSPORT_LIMITS.requestTimeoutMs,
      },
      retentionDays: LIBP2P_DA_MIN_RETENTION_DAYS,
      peers: [
        {
          signerIndex: 0,
          daVkey: member,
          peerId: LIBP2P_PEER_ID_A,
          multiaddrs: [`/dns4/da-a.example/tcp/4001/p2p/${LIBP2P_PEER_ID_A}`],
          roles: ["committee", "retrieval"],
        },
      ],
      producerPeerIds: [LIBP2P_PEER_ID_B],
    });
  });

  it("rejects DA URL environment overrides in libp2p mode", async () => {
    const dir = await tempDir();
    const { manifestPath, deploymentInfoPath } = await writeConfigFiles(
      dir,
      libp2pManifest("01".repeat(32)),
    );
    const baseEnv = libp2pConfigEnv(manifestPath, deploymentInfoPath);
    for (const [name, value] of Object.entries({
      DA_PAYLOAD_ENDPOINTS: "http://da-0.example",
      DA_PEER_ENDPOINTS: "0@http://da-1.example",
      DA_COORDINATOR_ENDPOINT: "http://coordinator.example",
      DA_PUBLIC_BASE_URL: "http://da-self.example",
    })) {
      await expect(
        loadCommitteeConfig({ ...baseEnv, [name]: value }),
      ).rejects.toThrow(new RegExp(name));
    }
  });

  it("requires a persistent libp2p private key source in libp2p mode", async () => {
    const dir = await tempDir();
    const { manifestPath, deploymentInfoPath } = await writeConfigFiles(
      dir,
      libp2pManifest("01".repeat(32)),
    );
    const baseEnv = libp2pConfigEnv(manifestPath, deploymentInfoPath);
    const missingKeyEnv: Record<string, string> = { ...baseEnv };
    delete missingKeyEnv.DA_LIBP2P_PRIVATE_KEY_SOURCE;

    await expect(loadCommitteeConfig(missingKeyEnv)).rejects.toThrow(
      /DA_LIBP2P_PRIVATE_KEY_SOURCE/,
    );
    await expect(
      loadCommitteeConfig({
        ...baseEnv,
        DA_LIBP2P_PRIVATE_KEY_SOURCE: "seed:abcd",
      }),
    ).rejects.toThrow(/DA_LIBP2P_PRIVATE_KEY_SOURCE seed/);
    await expect(
      loadCommitteeConfig({
        ...baseEnv,
        DA_LIBP2P_PRIVATE_KEY_SOURCE: "private-key:ed25519_sk_test",
      }),
    ).rejects.toThrow(/seed:, hex:, or file:/);
  });

  it("rejects URL-shaped DA manifest fields and values in libp2p mode", async () => {
    await expectLibp2pManifestRejects((manifest) => {
      (manifest.da_transport as Record<string, unknown>).baseUrl =
        "http://da-0.example";
    }, /baseUrl/);
    await expectLibp2pManifestRejects((manifest) => {
      (
        (manifest.da_committee as Record<string, unknown>).members as Record<
          string,
          unknown
        >[]
      )[0]!.peer_id = "https://da-0.example/peer";
    }, /HTTP\(S\) URL/);
  });

  it("rejects missing or unknown runtime-manifest root and nested keys", async () => {
    const cases: readonly {
      readonly mutate: (manifest: Record<string, unknown>) => void;
      readonly error: RegExp;
    }[] = [
      {
        mutate: (manifest) => {
          delete manifest.network;
        },
        error: /network is required/u,
      },
      {
        mutate: (manifest) => {
          manifest.unknown_root = true;
        },
        error: /unknown_root is unexpected/u,
      },
      {
        mutate: (manifest) => {
          const gossip = (
            manifest.da_transport as Record<string, Record<string, unknown>>
          ).gossip;
          gossip.unknown_nested = true;
        },
        error: /gossip\.unknown_nested is unexpected/u,
      },
      {
        mutate: (manifest) => {
          const committee = manifest.da_committee as {
            members: Record<string, unknown>[];
          };
          delete committee.members[0]!.roles;
        },
        error: /members\[0\]\.roles is required/u,
      },
    ];

    for (const testCase of cases) {
      await expectLibp2pManifestRejects(testCase.mutate, testCase.error);
    }
  });

  it("binds runtime-manifest network to deployment identity", async () => {
    await expectLibp2pManifestRejects((manifest) => {
      manifest.network = "Preview";
    }, /must exactly match contract deployment manifest network/u);
  });

  it("fails closed for invalid libp2p DA manifest security fields", async () => {
    const cases: readonly {
      readonly mutate: (manifest: Record<string, unknown>) => void;
      readonly error: RegExp;
    }[] = [
      {
        mutate: (manifest) => {
          manifest.schemaVersion = "unsupported-da-runtime-manifest";
        },
        error: /schemaVersion/,
      },
      {
        mutate: (manifest) => {
          (manifest.deployment as Record<string, unknown>).fingerprint =
            "cd".repeat(28);
        },
        error:
          /deployment\.fingerprint does not match the contract deployment's hubOraclePolicyId/,
      },
      {
        mutate: (manifest) => {
          (manifest.deployment as Record<string, unknown>).fingerprint = "ab";
        },
        error: /deployment[._ ]fingerprint/,
      },
      {
        mutate: (manifest) => {
          (
            manifest.da_transport as Record<string, unknown>
          ).no_http_da_transport = false;
        },
        error: /no_http_da_transport/,
      },
      {
        mutate: (manifest) => {
          (manifest.da_transport as Record<string, unknown>).retention_days =
            14;
        },
        error: /retention_days.*15/u,
      },
      {
        mutate: (manifest) => {
          (
            (manifest.da_transport as Record<string, unknown>).limits as Record<
              string,
              unknown
            >
          ).max_payload_bytes = DA_TRANSPORT_LIMITS.maxPayloadBytes + 1;
        },
        error: /max_payload_bytes/,
      },
      {
        mutate: (manifest) => {
          (
            (manifest.da_committee as Record<string, unknown>)
              .members as Record<string, unknown>[]
          )[0]!.roles = ["committee", "admin"];
        },
        error: /unrecognized libp2p DA role/,
      },
      {
        mutate: (manifest) => {
          (
            (manifest.da_committee as Record<string, unknown>)
              .members as Record<string, unknown>[]
          )[0]!.multiaddrs = [
            `/dns4/da-a.example/tcp/4001/p2p/${LIBP2P_PEER_ID_B}`,
          ];
        },
        error: /peer id must match/,
      },
    ];
    for (const testCase of cases) {
      await expectLibp2pManifestRejects(testCase.mutate, testCase.error);
    }
  }, 30_000);

  it("derives contracts from the Midgard node deployment-info format", async () => {
    const dir = await tempDir();
    const member = "01".repeat(32);
    const manifestPath = join(dir, "manifest.json");
    const deploymentInfoPath = join(dir, "deployment.json");
    await writeMinimalDeploymentInfo(deploymentInfoPath);
    const manifest = libp2pManifest(member, ["committee", "retrieval"]);
    const expectedDeployment = parseMidgardNodeDeploymentInfo(
      JSON.parse(await readFile(deploymentInfoPath, "utf8")) as Record<
        string,
        unknown
      >,
      "Preprod",
    );
    await writeFile(manifestPath, JSON.stringify(manifest));
    const config = await loadCommitteeConfig({
      ...libp2pConfigEnv(manifestPath, deploymentInfoPath),
      DA_SIGNER_INDEX: "0",
      DA_SIGNER_KEY_SOURCE: "hex:" + "00".repeat(32),
    });

    expect(config.daParamsGovernorPolicyId).toBe(
      expectedDeployment.daParamsGovernor.policyId,
    );
    expect(config.daParamsGovernorAddress).toBe(
      expectedDeployment.daParamsGovernor.spendingScriptAddress,
    );
    expect(config.stateQueuePolicyId).toBe(
      expectedDeployment.stateQueue.policyId,
    );
    expect(config.stateQueueAddress).toBe(
      expectedDeployment.stateQueue.spendingScriptAddress,
    );
    expect(config.midgardNodeDeployment?.stateQueue.spend.scriptHash).toBe(
      expectedDeployment.stateQueue.spend.scriptHash,
    );
  });

  it("fails closed when required deployment contract fields are absent", async () => {
    const dir = await tempDir();
    const manifestPath = join(dir, "manifest.json");
    const deploymentInfoPath = join(dir, "deployment.json");
    const deploymentInfo = await readDaDeploymentFixture();
    delete (deploymentInfo.contracts as Record<string, unknown>)
      .daVerifierWithdraw;
    const manifest = libp2pManifest("01".repeat(32), ["committee"]);
    await writeFile(manifestPath, JSON.stringify(manifest));
    await writeFile(deploymentInfoPath, JSON.stringify(deploymentInfo));
    await expect(
      loadCommitteeConfig({
        ...libp2pConfigEnv(manifestPath, deploymentInfoPath),
        DA_SIGNER_INDEX: "0",
        DA_SIGNER_KEY_SOURCE: "hex:" + "00".repeat(32),
      }),
    ).rejects.toThrow(/contracts\.daVerifierWithdraw is required/);
  });

  it("rejects a manifest that omits a non-DA V1 contract", async () => {
    const dir = await tempDir();
    const manifestPath = join(dir, "manifest.json");
    const deploymentInfoPath = join(dir, "deployment.json");
    const deploymentInfo = await readDaDeploymentFixture();
    delete (deploymentInfo.contracts as Record<string, unknown>).depositSpend;
    const manifest = libp2pManifest("01".repeat(32), ["committee"]);
    await writeFile(manifestPath, JSON.stringify(manifest));
    await writeFile(deploymentInfoPath, JSON.stringify(deploymentInfo));
    await expect(
      loadCommitteeConfig(libp2pConfigEnv(manifestPath, deploymentInfoPath)),
    ).rejects.toThrow(/contracts\.depositSpend is required/);
  });
});

const expectLibp2pManifestRejects = async (
  mutate: (manifest: Record<string, unknown>) => void,
  error: RegExp,
): Promise<void> => {
  const dir = await tempDir();
  const manifest = libp2pManifest("01".repeat(32));
  mutate(manifest);
  const { manifestPath, deploymentInfoPath } = await writeConfigFiles(
    dir,
    manifest,
  );
  await expect(
    loadCommitteeConfig(libp2pConfigEnv(manifestPath, deploymentInfoPath)),
  ).rejects.toThrow(error);
};
