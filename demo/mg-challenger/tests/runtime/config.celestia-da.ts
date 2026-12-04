import { mkdtemp, readFile, rm, writeFile } from "node:fs/promises";

import { afterEach, describe, expect, it } from "vitest";

import { parseWatcherConfig } from "../../src/runtime/config.js";
import { WatcherPermanentRefusalError } from "../../src/runtime/permanent-refusal.js";
import { createWatcherStartupProgress } from "../../src/runtime/startup-progress.js";
import { prepareWatcherRuntimeAuthority } from "../../src/runtime/watcher-runtime.prepare-authority.js";
import { createRuntimeFromAdmittedConfig } from "../../src/storage/retained-da-runtime.watcher-retained-da-libp2p-transport.js";
import { makeWatcherDeploymentAuthorityFixture } from "../support/deployment-authority-fixture.build-watcher-deployment-authority-fixture.js";
import { writeWatcherRuntimeProcessConfig } from "../support/watcher-runtime-process-config.js";
import {
  PEER_A,
  rejected,
  validConfig,
} from "./config.explicit-local-devnet-configuration.js";

const tempDirs: string[] = [];

afterEach(async () => {
  await Promise.all(
    tempDirs
      .splice(0)
      .map((path) => rm(path, { recursive: true, force: true })),
  );
});

describe("watcher DA scheme configuration", () => {
  it("admits celestia-v1 with empty da.peers and freezes da.scheme", () => {
    const input = validConfig();
    const parsed = parseWatcherConfig({
      ...input,
      da: {
        scheme: "celestia-v1",
        peers: [],
        requestTimeoutMs: input.da.requestTimeoutMs,
        maxConcurrency: input.da.maxConcurrency,
      },
    });
    expect(parsed.da.scheme).toBe("celestia-v1");
    expect(parsed.da.peers).toEqual([]);
    expect(Object.isFrozen(parsed.da)).toBe(true);
    expect(Object.isFrozen(parsed.da.peers)).toBe(true);
  });

  it("refuses non-empty peers or stackLoopbackPeers under celestia-v1", () => {
    const input = validConfig();
    rejected(
      () =>
        parseWatcherConfig({
          ...input,
          da: {
            scheme: "celestia-v1",
            peers: [PEER_A],
            requestTimeoutMs: input.da.requestTimeoutMs,
            maxConcurrency: input.da.maxConcurrency,
          },
        }),
      "out_of_bounds",
      "$.da.peers",
    );
    rejected(
      () =>
        parseWatcherConfig({
          ...input,
          da: {
            scheme: "celestia-v1",
            peers: [],
            stackLoopbackPeers: true,
            requestTimeoutMs: input.da.requestTimeoutMs,
            maxConcurrency: input.da.maxConcurrency,
          },
        }),
      "invalid_value",
      "$.da.stackLoopbackPeers",
    );
  });

  it("refuses empty peers under committee-v1, unknown DA schemes, and explicit undefined scheme", () => {
    const input = validConfig();
    rejected(
      () =>
        parseWatcherConfig({
          ...input,
          da: {
            scheme: "committee-v1",
            peers: [],
            requestTimeoutMs: input.da.requestTimeoutMs,
            maxConcurrency: input.da.maxConcurrency,
          },
        }),
      "out_of_bounds",
      "$.da.peers",
    );
    rejected(
      () =>
        parseWatcherConfig({
          ...input,
          da: {
            scheme: "ipfs-v1",
            peers: [PEER_A],
            requestTimeoutMs: input.da.requestTimeoutMs,
            maxConcurrency: input.da.maxConcurrency,
          },
        }),
      "invalid_value",
      "$.da.scheme",
    );
    rejected(
      () =>
        parseWatcherConfig({
          ...input,
          da: {
            scheme: undefined,
            peers: [PEER_A],
            requestTimeoutMs: input.da.requestTimeoutMs,
            maxConcurrency: input.da.maxConcurrency,
          },
        }),
      "invalid_value",
      "$.da.scheme",
    );
  });

  it("refuses opening libp2p retained-DA transport when da.peers is empty", async () => {
    const input = validConfig();
    const celestiaConfig = parseWatcherConfig({
      ...input,
      da: {
        scheme: "celestia-v1",
        peers: [],
        requestTimeoutMs: input.da.requestTimeoutMs,
        maxConcurrency: input.da.maxConcurrency,
      },
    });
    const verifiedIdentity = makeWatcherDeploymentAuthorityFixture().result;
    await expect(
      createRuntimeFromAdmittedConfig(
        { deploymentIdentity: verifiedIdentity },
        celestiaConfig,
      ),
    ).rejects.toThrow(
      /production retained-DA runtime requires at least one DA peer/u,
    );
  });

  it("refuses startup authority preparation when watcher da.scheme disagrees with deployment manifest", async () => {
    const dir = await mkdtemp("/var/tmp/midgard-watcher-celestia-");
    tempDirs.push(dir);
    const base = await writeWatcherRuntimeProcessConfig(dir);
    const rawRuntime = JSON.parse(
      await readFile(base.watcherRuntimeConfigPath, "utf8"),
    ) as Record<string, unknown> & { da: Record<string, unknown> };
    const celestiaRaw = {
      ...rawRuntime,
      da: {
        scheme: "celestia-v1",
        peers: [],
        requestTimeoutMs: rawRuntime.da.requestTimeoutMs,
        maxConcurrency: rawRuntime.da.maxConcurrency,
      },
    };
    await writeFile(base.watcherRuntimeConfigPath, JSON.stringify(celestiaRaw));
    const mismatchedConfig = {
      ...base,
      watcherConfig: parseWatcherConfig(celestiaRaw),
      availability: undefined,
    };
    const error = await prepareWatcherRuntimeAuthority(
      { config: mismatchedConfig },
      createWatcherStartupProgress(undefined),
    ).then(
      () => {
        throw new Error("expected authority preparation to refuse");
      },
      (err: unknown) => err,
    );
    expect(error).toBeInstanceOf(WatcherPermanentRefusalError);
    expect((error as Error).message).toMatch(
      /watcher da_configuration refused:.*does not match verified deployment manifest DA scheme/u,
    );
  });
});
