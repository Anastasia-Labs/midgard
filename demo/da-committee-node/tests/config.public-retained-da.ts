import { describe, expect, it } from "vitest";

import { loadCommitteeConfig } from "../src/config.load-committee-config.js";
import { loadPublicRetainedDaRuntimeConfig } from "../src/public-retained-da-config.js";
import { tempDir } from "./helpers.js";
import {
  LIBP2P_PEER_ID_PUBLIC,
  libp2pConfigEnv,
  libp2pManifest,
  writeConfigFiles,
} from "./helpers/committee-config-files.js";

describe("public retained DA configuration", () => {
  it("loads the manifest-bound public retained-DA process with only its read-only authority", async () => {
    const dir = await tempDir();
    const { manifestPath, deploymentInfoPath } = await writeConfigFiles(
      dir,
      libp2pManifest("01".repeat(32)),
    );
    const publicProcessEnv = {
      MIDGARD_DEPLOYMENT_MANIFEST_PATH: manifestPath,
      MIDGARD_CONTRACT_DEPLOYMENT_INFO_PATH: deploymentInfoPath,
      DA_PUBLIC_RETAINED_DA_ENABLED: "true",
      DA_PUBLIC_RETAINED_DA_PRIVATE_KEY_SOURCE: `seed:${"03".repeat(32)}`,
      DA_PUBLIC_RETAINED_DA_DATABASE_URL:
        "postgresql://public_reader@localhost/midgard",
      DA_PUBLIC_RETAINED_DA_DATABASE_ROLE: "public_reader",
      DA_PUBLIC_RETAINED_DA_BLOB_STORE_PATH: "/var/lib/midgard-da/blobs",
    };
    const enabled = await loadPublicRetainedDaRuntimeConfig(publicProcessEnv);
    expect(enabled.publicRetainedDa).toMatchObject({
      peerId: LIBP2P_PEER_ID_PUBLIC,
      listenMultiaddrs: ["/ip4/0.0.0.0/tcp/0"],
      announceMultiaddrs: [
        `/dns4/public-da.example/tcp/4002/p2p/${LIBP2P_PEER_ID_PUBLIC}`,
      ],
      protocols: ["manifest-by-header", "blob-by-id"],
    });
    expect(enabled.databaseRole).toBe("public_reader");
    expect(enabled.blobStorePath).toBe("/var/lib/midgard-da/blobs");
    for (const blobStorePath of [undefined, " "])
      await expect(
        loadPublicRetainedDaRuntimeConfig({
          ...publicProcessEnv,
          DA_PUBLIC_RETAINED_DA_BLOB_STORE_PATH: blobStorePath,
        }),
      ).rejects.toThrow(/^DA_PUBLIC_RETAINED_DA_BLOB_STORE_PATH is required$/u);

    const {
      DA_PUBLIC_RETAINED_DA_PRIVATE_KEY_SOURCE: _publicPrivateKey,
      ...missingPublicKeyEnv
    } = publicProcessEnv;
    await expect(
      loadPublicRetainedDaRuntimeConfig(missingPublicKeyEnv),
    ).rejects.toThrow(/DA_PUBLIC_RETAINED_DA_PRIVATE_KEY_SOURCE/);
    await expect(
      loadCommitteeConfig({
        ...libp2pConfigEnv(manifestPath, deploymentInfoPath),
        DA_PUBLIC_RETAINED_DA_ENABLED: "true",
        DA_PUBLIC_RETAINED_DA_PRIVATE_KEY_SOURCE: `seed:${"03".repeat(32)}`,
      }),
    ).rejects.toThrow(/dedicated midgard-public-retained-da process/u);
  });
});
