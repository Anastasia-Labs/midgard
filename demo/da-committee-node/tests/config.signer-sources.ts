import { writeFile } from "node:fs/promises";
import { join } from "node:path";
import { inspect } from "node:util";

import { loadRuntimeConfig } from "@al-ft/midgard-core/runtime-config";
import { describe, expect, it } from "vitest";

import { loadCommitteeConfig } from "../src/config.load-committee-config.js";
import { tempDir } from "./helpers.js";
import {
  LIBP2P_PEER_ID_A,
  LIBP2P_PEER_ID_B,
  libp2pConfigEnv,
  libp2pManifest,
  writeConfigFiles,
} from "./helpers/committee-config-files.js";

describe("loadCommitteeConfig indexed signer sources", () => {
  const fakeSources = {
    DA_SIGNER_KEY_SOURCE_0: `hex:${"10".repeat(32)}`,
    DA_SIGNER_KEY_SOURCE_1: `hex:${"20".repeat(32)}`,
  };
  const fixture = async () => {
    const dir = await tempDir();
    const manifest = libp2pManifest("01".repeat(32));
    manifest.da_committee = {
      threshold: 1,
      members: [
        {
          signer_index: 0,
          da_vkey: "01".repeat(32),
          peer_id: LIBP2P_PEER_ID_A,
          multiaddrs: [`/dns4/da-a.example/tcp/4001/p2p/${LIBP2P_PEER_ID_A}`],
          roles: ["committee", "retrieval"],
        },
        {
          signer_index: 1,
          da_vkey: "02".repeat(32),
          peer_id: LIBP2P_PEER_ID_B,
          multiaddrs: [`/dns4/da-b.example/tcp/4001/p2p/${LIBP2P_PEER_ID_B}`],
          roles: ["committee", "retrieval"],
        },
      ],
    };
    const { manifestPath, deploymentInfoPath } = await writeConfigFiles(
      dir,
      manifest,
    );
    return { dir, env: libp2pConfigEnv(manifestPath, deploymentInfoPath) };
  };

  it.each([0, 1] as const)(
    "selects only signer %i from one indexed source map",
    async (index) => {
      const { env } = await fixture();
      const config = await loadCommitteeConfig({
        ...env,
        ...fakeSources,
        DA_SIGNER_INDEX: String(index),
      });
      expect(config.signerIndex).toBe(index);
      expect(config.signerKeySource).toBe(
        fakeSources[`DA_SIGNER_KEY_SOURCE_${index}`],
      );
      expect(config.signerKeySource).not.toBe(
        fakeSources[`DA_SIGNER_KEY_SOURCE_${index === 0 ? 1 : 0}`],
      );
      expect(
        config.daTransport.peers.map((member) => member.signerIndex),
      ).toEqual([0, 1]);
    },
  );

  it("preserves explicit single-source selection", async () => {
    const { env } = await fixture();
    await expect(
      loadCommitteeConfig({
        ...env,
        DA_SIGNER_INDEX: "1",
        DA_SIGNER_KEY_SOURCE: fakeSources.DA_SIGNER_KEY_SOURCE_1,
      }),
    ).resolves.toMatchObject({
      signerIndex: 1,
      signerKeySource: fakeSources.DA_SIGNER_KEY_SOURCE_1,
    });
  });

  it("uses the process-selected index over the shared YAML default", async () => {
    const { dir, env: base } = await fixture();
    await writeFile(
      join(dir, "config.yaml"),
      [
        'DA_SIGNER_INDEX: "0"',
        `DA_SIGNER_KEY_SOURCE_0: "${fakeSources.DA_SIGNER_KEY_SOURCE_0}"`,
        `DA_SIGNER_KEY_SOURCE_1: "${fakeSources.DA_SIGNER_KEY_SOURCE_1}"`,
      ].join("\n"),
    );
    const env: NodeJS.ProcessEnv = { ...base, DA_SIGNER_INDEX: "1" };
    loadRuntimeConfig({ env, cwd: dir });
    expect(env.DA_SIGNER_INDEX).toBe("1");
    expect(env.DA_SIGNER_KEY_SOURCE_0).toBe(fakeSources.DA_SIGNER_KEY_SOURCE_0);
    expect(env.DA_SIGNER_KEY_SOURCE_1).toBe(fakeSources.DA_SIGNER_KEY_SOURCE_1);
    await expect(loadCommitteeConfig(env)).resolves.toMatchObject({
      signerIndex: 1,
      signerKeySource: fakeSources.DA_SIGNER_KEY_SOURCE_1,
    });
  });

  const malformedSources: readonly {
    readonly label: string;
    readonly overrides: Record<string, string | undefined>;
    readonly message: RegExp;
  }[] = [
    {
      label: "mixed single and indexed source",
      overrides: { DA_SIGNER_KEY_SOURCE: "fake-secret-not-for-errors" },
      message: /not both/u,
    },
    {
      label: "missing selected index",
      overrides: { DA_SIGNER_INDEX: undefined },
      message: /required to select an indexed signer/u,
    },
    {
      label: "absent selected source",
      overrides: { DA_SIGNER_INDEX: "2" },
      message: /No indexed DA signer source matches/u,
    },
    {
      label: "empty suffix",
      overrides: { DA_SIGNER_KEY_SOURCE_: "fake-secret-not-for-errors" },
      message: /canonical indices/u,
    },
    {
      label: "nonnumeric suffix",
      overrides: { DA_SIGNER_KEY_SOURCE_fake: "fake-secret-not-for-errors" },
      message: /canonical indices/u,
    },
    {
      label: "noncanonical padded suffix",
      overrides: { DA_SIGNER_KEY_SOURCE_01: "fake-secret-not-for-errors" },
      message: /canonical indices/u,
    },
    {
      label: "negative suffix",
      overrides: { "DA_SIGNER_KEY_SOURCE_-1": "fake-secret-not-for-errors" },
      message: /canonical indices/u,
    },
    {
      label: "fractional suffix",
      overrides: { "DA_SIGNER_KEY_SOURCE_1.0": "fake-secret-not-for-errors" },
      message: /canonical indices/u,
    },
    {
      label: "out-of-range suffix",
      overrides: { DA_SIGNER_KEY_SOURCE_256: "fake-secret-not-for-errors" },
      message: /canonical indices/u,
    },
    {
      label: "empty selected source",
      overrides: { DA_SIGNER_KEY_SOURCE_0: "" },
      message: /nonempty values/u,
    },
    {
      label: "blank unselected source",
      overrides: { DA_SIGNER_KEY_SOURCE_1: "  " },
      message: /nonempty values/u,
    },
    {
      label: "undefined unselected source",
      overrides: { DA_SIGNER_KEY_SOURCE_1: undefined },
      message: /nonempty values/u,
    },
    {
      label: "out-of-range selected index",
      overrides: { DA_SIGNER_INDEX: "256" },
      message: /must fit in one byte/u,
    },
    {
      label: "invalid selected index",
      overrides: { DA_SIGNER_INDEX: "fake-secret-not-for-errors" },
      message: /must be a non-negative integer/u,
    },
  ];
  it.each(malformedSources)(
    "rejects $label without disclosing any key source",
    async ({ overrides, message }) => {
      const { env } = await fixture();
      let failure: unknown;
      try {
        await loadCommitteeConfig({
          ...env,
          ...fakeSources,
          DA_SIGNER_INDEX: "0",
          ...overrides,
        });
      } catch (error) {
        failure = error;
      }
      expect(failure).toBeInstanceOf(Error);
      expect(failure).toMatchObject({
        message: expect.stringMatching(message),
      });
      const diagnostic = inspect(failure, { depth: 10 });
      expect(diagnostic).not.toContain("fake-secret-not-for-errors");
      expect(diagnostic).not.toContain(fakeSources.DA_SIGNER_KEY_SOURCE_0);
      expect(diagnostic).not.toContain(fakeSources.DA_SIGNER_KEY_SOURCE_1);
    },
  );
});
