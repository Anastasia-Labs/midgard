import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { softFeedGossipTopic } from "@al-ft/midgard-core/soft-feed";
import { afterEach, describe, expect, it } from "vitest";

import {
  mgNodeSoftFeedEnabled,
  resolveSoftFeedRelayStartOptions,
  runMgNodeCli,
  validateMgNodeConfigNumerics,
} from "../src/cli.js";
import { parseMgNodeCliArgs } from "../src/cli-args.js";
import type { MgNodeConfigFile } from "../src/manifest-config.js";

const dirs: string[] = [];
const cleanups: (() => Promise<void> | void)[] = [];

const scratch = (prefix: string): string => {
  const dir = mkdtempSync(join(tmpdir(), prefix));
  dirs.push(dir);
  return dir;
};

afterEach(async () => {
  while (cleanups.length > 0) {
    await cleanups.pop()!();
  }
  for (const dir of dirs.splice(0)) {
    rmSync(dir, { recursive: true, force: true });
  }
});

const POLICY_ID = "ab".repeat(28);
const OP_KEY_1 = "11".repeat(28);
const OP_KEY_2 = "22".repeat(28);

describe("mg-node CLI relay manifest resolution, allowlist fail-closed, and config validation", () => {
  it("keeps the same relay peer ID when restarting from the manifest and data directory", async () => {
    const dir = scratch("mg-node-cli-relay-");
    const manifestPath = join(dir, "contract-deployment-info.json");
    writeFileSync(
      manifestPath,
      JSON.stringify({
        contracts: {
          hubOracleMint: { scriptHash: POLICY_ID },
        },
      }),
    );

    const args = [
      "--data-dir",
      dir,
      "--soft-feed-relay",
      "--manifest",
      manifestPath,
      "--soft-feed-relay-listen",
      "/ip4/127.0.0.1/tcp/0",
      "--soft-feed-relay-allowed-operator",
      OP_KEY_1.toUpperCase(),
      "--soft-feed-relay-allowed-operator",
      OP_KEY_2,
    ];
    const res = await runMgNodeCli(args);
    expect(res.kind).toBe("relay");
    if (res.kind === "relay") {
      await res.relay.close();
      const restarted = await runMgNodeCli(args);
      if (restarted.kind !== "relay") throw new Error("Expected relay");
      cleanups.push(() => restarted.relay.close());
      expect(restarted.relay.peerId).toBe(res.relay.peerId);
      expect(res.relay.topic).toBe(softFeedGossipTopic(POLICY_ID));
      expect(res.relay.multiaddrs.length).toBeGreaterThan(0);
    }

    // Legacy snake_case key is not accepted as hubOracleMint.
    const badManifestPath = join(dir, "snake-manifest.json");
    writeFileSync(
      badManifestPath,
      JSON.stringify({
        contracts: {
          hub_oracle_mint: { scriptHash: POLICY_ID },
        },
      }),
    );
    expect(() =>
      resolveSoftFeedRelayStartOptions(
        parseMgNodeCliArgs([
          "--soft-feed-relay",
          "--manifest",
          badManifestPath,
          "--soft-feed-relay-allowed-operator",
          OP_KEY_1,
        ]),
      ),
    ).toThrow(/requires --hub-oracle-policy-id, --manifest, or --config/u);
  });

  it("has the soft feed on unless --no-soft-feed or a config's softFeed: false turns it off", () => {
    expect(mgNodeSoftFeedEnabled(parseMgNodeCliArgs([]), {})).toBe(true);
    expect(
      mgNodeSoftFeedEnabled(parseMgNodeCliArgs(["--no-soft-feed"]), {}),
    ).toBe(false);
    expect(
      mgNodeSoftFeedEnabled(parseMgNodeCliArgs([]), { softFeed: false }),
    ).toBe(false);
  });

  it("takes the metrics listener from --metrics-listen", () => {
    expect(
      parseMgNodeCliArgs(["--metrics-listen", "0.0.0.0:9465"]).metricsListen,
    ).toEqual({ host: "0.0.0.0", port: 9465 });
    expect(() => parseMgNodeCliArgs(["--metrics-listen", "nonsense"])).toThrow(
      "Invalid --metrics-listen (expected host:port): nonsense",
    );
  });

  it("fails closed in --soft-feed-relay without allowed operators and supports config allowlist", () => {
    const dir = scratch("mg-node-cli-allowlist-");
    const manifestPath = join(dir, "manifest.json");
    writeFileSync(
      manifestPath,
      JSON.stringify({
        contracts: { hubOracleMint: { scriptHash: POLICY_ID } },
      }),
    );

    expect(() =>
      resolveSoftFeedRelayStartOptions(
        parseMgNodeCliArgs(["--soft-feed-relay", "--manifest", manifestPath]),
      ),
    ).toThrow(/--soft-feed-relay-allowed-operator/u);

    expect(() =>
      parseMgNodeCliArgs([
        "--soft-feed-relay",
        "--soft-feed-relay-allowed-operator",
        "not-56-hex",
      ]),
    ).toThrow(/Invalid --soft-feed-relay-allowed-operator/u);

    const cfgPath = join(dir, "config.json");
    writeFileSync(
      cfgPath,
      JSON.stringify({
        deployment: { hubOracleMint: POLICY_ID },
        softFeedRelayAllowedOperators: [OP_KEY_1.toUpperCase(), OP_KEY_2],
      }),
    );
    const resolved = resolveSoftFeedRelayStartOptions(
      parseMgNodeCliArgs(["--soft-feed-relay", "--config", cfgPath]),
    );
    expect(resolved.hubOraclePolicyId).toBe(POLICY_ID);
    expect(resolved.allowedOperatorKeys).toEqual([OP_KEY_1, OP_KEY_2]);
  });

  it("rejects NaN, non-positive, non-integer, and out-of-range numeric JSON config fields", () => {
    const valid = validateMgNodeConfigNumerics({
      softFeedMaxTxs: 100,
      softFeedMaxOutputs: 200,
      softFeedMaxBytes: 1_048_576,
      submitBatchWindowMs: 0,
      submitBatchMaxTxs: 512,
    } as MgNodeConfigFile);
    expect(valid).toEqual({
      softFeedMaxTxs: 100,
      softFeedMaxOutputs: 200,
      softFeedMaxBytes: 1_048_576,
      submitBatchWindowMs: 0,
      submitBatchMaxTxs: 512,
    });

    const badCases: readonly Record<string, unknown>[] = [
      { softFeedMaxTxs: Number.NaN },
      { softFeedMaxTxs: 0 },
      { maxSubmitTxCborBytes: Number.NaN },
      { maxSubmitTxCborBytes: 295_042 },
      { softFeedMaxTxs: -10 },
      { softFeedMaxTxs: "100" },
      { softFeedMaxOutputs: 1.5 },
      { softFeedMaxOutputs: 0 },
      { softFeedMaxBytes: -1 },
      { softFeedMaxBytes: null },
      { submitBatchWindowMs: -1 },
      { submitBatchWindowMs: 1_001 },
      { submitBatchWindowMs: Number.NaN },
      { submitBatchMaxTxs: 0 },
      { submitBatchMaxTxs: 513 },
      { submitBatchMaxTxs: Number.POSITIVE_INFINITY },
    ];
    for (const bad of badCases) {
      expect(() =>
        validateMgNodeConfigNumerics(bad as unknown as MgNodeConfigFile),
      ).toThrow(/Invalid config field/u);
    }
  });
});
