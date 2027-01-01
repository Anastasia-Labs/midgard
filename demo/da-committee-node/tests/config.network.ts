import { writeFile } from "node:fs/promises";
import { join } from "node:path";

import * as deploymentProfile from "@al-ft/midgard-core/deployment-profile";
import { describe, expect, it, vi } from "vitest";

import { loadCommitteeConfig } from "../src/config.load-committee-config.js";
import { tempDir } from "./helpers.js";
import {
  libp2pConfigEnv,
  libp2pManifest,
  writeConfigFiles,
} from "./helpers/committee-config-files.js";
import { readDaDeploymentFixture } from "./helpers/deployment-fixture.js";

describe("committee network configuration", () => {
  it("requires and binds an explicit network magic for Custom local-node authority", async () => {
    const localProfile =
      deploymentProfile.DEPLOYMENT_PROFILES["local-devnet-testing"];
    const localDigest =
      deploymentProfile.DEPLOYMENT_PROFILE_DIGESTS["local-devnet-testing"];
    const binding = vi
      .spyOn(deploymentProfile, "verifyDeploymentProfileBinding")
      .mockImplementation((profile, digest, network) => {
        expect(profile).toEqual(localProfile);
        expect(digest).toBe(localDigest);
        expect(network).toBe("Custom");
      });
    try {
      const dir = await tempDir();
      const deployment = await readDaDeploymentFixture();
      const customDeployment = {
        ...deployment,
        network: "Custom",
        deploymentProfile: localProfile,
        deploymentProfileDigest: localDigest,
      };
      const manifest = libp2pManifest("01".repeat(32), [
        "committee",
        "retrieval",
      ]);
      manifest.network = "Custom";
      const manifestPath = join(dir, "manifest.json");
      const deploymentInfoPath = join(dir, "deployment.json");
      await writeFile(manifestPath, JSON.stringify(manifest));
      await writeFile(deploymentInfoPath, JSON.stringify(customDeployment));
      const baseEnv = libp2pConfigEnv(manifestPath, deploymentInfoPath);

      await expect(loadCommitteeConfig(baseEnv)).rejects.toThrow(
        /CARDANO_NETWORK_MAGIC is required for Custom/,
      );
      for (const invalid of ["-1", "0", "00", "01", "1.5", "4294967296"]) {
        await expect(
          loadCommitteeConfig({ ...baseEnv, CARDANO_NETWORK_MAGIC: invalid }),
        ).rejects.toThrow(/^CARDANO_NETWORK_MAGIC must be .+ non-zero /u);
      }

      const config = await loadCommitteeConfig({
        ...baseEnv,
        CARDANO_NETWORK_MAGIC: "424242",
      });
      expect(config.cardanoL1Source).toEqual({ networkMagic: 424242 });
    } finally {
      binding.mockRestore();
    }
  });

  it("rejects explicit network magic for named networks", async () => {
    const dir = await tempDir();
    const { manifestPath, deploymentInfoPath } = await writeConfigFiles(
      dir,
      libp2pManifest("01".repeat(32)),
    );
    await expect(
      loadCommitteeConfig({
        ...libp2pConfigEnv(manifestPath, deploymentInfoPath),
        CARDANO_NETWORK_MAGIC: "2",
      }),
    ).rejects.toThrow(/must be omitted for named Cardano networks/);
  });

  it("derives the preprod network magic for a named network", async () => {
    const dir = await tempDir();
    const { manifestPath, deploymentInfoPath } = await writeConfigFiles(
      dir,
      libp2pManifest("01".repeat(32)),
    );
    const config = await loadCommitteeConfig(
      libp2pConfigEnv(manifestPath, deploymentInfoPath),
    );
    expect(config.cardanoL1Source).toEqual({ networkMagic: 1 });
  });
});
