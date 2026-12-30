import {
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { afterEach, describe, expect, it } from "vitest";

import {
  buildShardProcessEnv,
  computeDefaultShardCount,
  estimateFamilyWeightSec,
  FORCED_INVALID_MARKED_VALID_CATEGORY,
  packShardsLpt,
  planShards,
  planTemplatePorts,
  rewriteClonedWatcherShardFiles,
  SHARDED_PORT_BASE_OFFSET,
  SHARDED_POSTGRES_TUNING,
  shardFamilyResultPath,
  type ShardWorkItem,
  validateShardBaseDir,
} from "./sharded-plan.js";
import {
  collectShardFamilyResults,
  computeTemplateCacheKey,
} from "./sharded-runtime.js";

const dirs: string[] = [];
const scratch = () => {
  const dir = mkdtempSync(join(tmpdir(), "wj-sharded-plan-"));
  dirs.push(dir);
  return dir;
};

afterEach(() => {
  for (const dir of dirs.splice(0))
    rmSync(dir, { recursive: true, force: true });
});

describe("sharded watcher-journeys planning", () => {
  it("LPT bin-packs 31 user-event + 21 direct/forced families evenly across 8 shards", () => {
    const items: ShardWorkItem[] = [
      ...Array.from({ length: 31 }, (_, i) => ({
        name: `userEvent_${String(i).padStart(2, "0")}`,
        forcedInvalid: false,
        userEvents: 1,
        historyBlocks: 0,
        weightSec: estimateFamilyWeightSec({ userEvents: 1 }),
      })),
      ...Array.from({ length: 20 }, (_, i) => ({
        name: `direct_${String(i).padStart(2, "0")}`,
        forcedInvalid: false,
        userEvents: 0,
        historyBlocks: 0,
        weightSec: estimateFamilyWeightSec({ userEvents: 0 }),
      })),
      {
        name: FORCED_INVALID_MARKED_VALID_CATEGORY,
        forcedInvalid: true,
        userEvents: 1,
        historyBlocks: 0,
        weightSec: estimateFamilyWeightSec({ userEvents: 1 }),
      },
    ];
    const packed = packShardsLpt(items, 8);
    expect(packed).toHaveLength(8);
    const totalAssigned = packed.reduce((sum, s) => sum + s.items.length, 0);
    expect(totalAssigned).toBe(52);
    const weights = packed.map((s) => s.estimatedWeightSec);
    // 32 heavy (365s) + 20 light (45s) across 8 shards -> each shard gets 4 heavy + 2..3 light!
    expect(Math.max(...weights) - Math.min(...weights)).toBeLessThanOrEqual(45);
    expect(packed.filter((s) => s.includeForcedInvalid)).toHaveLength(1);
  });

  it("bounds default shard count safely by RAM, CPU, and max cap", () => {
    expect(
      computeDefaultShardCount({
        totalItems: 52,
        availableRamGb: 24,
        cpus: 32,
      }),
    ).toBe(8);
    expect(
      computeDefaultShardCount({
        totalItems: 52,
        availableRamGb: 10,
        cpus: 32,
      }),
    ).toBe(2);
    expect(
      computeDefaultShardCount({
        totalItems: 4,
        availableRamGb: 40,
        cpus: 32,
      }),
    ).toBe(4);
  });

  it("rejects /tmp base paths and sun_path-overflowing shard directories", () => {
    expect(() => validateShardBaseDir("/tmp/wj", 2)).toThrow(
      /must not be under \/tmp/u,
    );
    expect(() => validateShardBaseDir(`/${"a".repeat(80)}`, 2)).toThrow(
      /sun_path limit/u,
    );
    expect(() => validateShardBaseDir("/var/tmp/wj-run", 8)).not.toThrow();
  });

  it("plans non-overlapping ports and rewrites cloned shard files", () => {
    const assignments = packShardsLpt(
      [
        {
          name: "invalidSignature",
          forcedInvalid: false,
          userEvents: 0,
          historyBlocks: 0,
          weightSec: 45,
        },
        {
          name: "minAda",
          forcedInvalid: false,
          userEvents: 1,
          historyBlocks: 0,
          weightSec: 365,
        },
      ],
      2,
    );
    const planned = planShards({
      baseDir: "/var/tmp/wj-test",
      assignments,
      worktreeHash: "deadbeef",
      portOffset: 20,
      runTag: "99",
    });
    expect(planned).toHaveLength(2);
    const allPorts = planned.flatMap((s) => [
      s.ogmiosPort,
      s.kupoPort,
      s.postgresPort,
    ]);
    expect(new Set(allPorts).size).toBe(6);
    expect(planned[0]!.composeProject).toBe(
      "midgard_isolated_chain_deadbeef_wj_99_s0",
    );
    expect(planned[1]!.composeProject).toBe(
      "midgard_isolated_chain_deadbeef_wj_99_s1",
    );

    const shardDir = scratch();
    mkdirSync(join(shardDir, "config"), { recursive: true });
    writeFileSync(
      join(shardDir, "run.env"),
      [
        "MIDGARD_ISOLATED_CHAIN_RUN_ID=tpl",
        "MIDGARD_ISOLATED_CHAIN_RUN_DIR=/tpl/dir",
        "MIDGARD_ISOLATED_CHAIN_COMPOSE_PROJECT=midgard_isolated_chain_tpl",
        "MIDGARD_ISOLATED_CHAIN_OGMIOS_PORT=2337",
        "MIDGARD_ISOLATED_CHAIN_KUPO_PORT=2442",
        "MIDGARD_ISOLATED_CHAIN_POSTGRES_PORT=5544",
        "MIDGARD_ISOLATED_CHAIN_POSTGRES_DATABASE=midgard_isolated_chain_tpl",
      ].join("\n"),
    );
    writeFileSync(
      join(shardDir, "config/config.json"),
      JSON.stringify({
        ByronGenesisFile: "/tpl/dir/genesis/byron-genesis.json",
        ShelleyGenesisFile: "/tpl/dir/genesis/shelley-genesis.json",
        Protocol: "Cardano",
      }),
    );
    writeFileSync(
      join(shardDir, "compose.host-paths.json"),
      JSON.stringify({
        services: {
          "cardano-node": {
            volumes: ["/tpl/dir/genesis:/tpl/dir/genesis:ro"],
          },
        },
      }),
    );
    rewriteClonedWatcherShardFiles({
      templateDir: "/tpl/dir",
      shard: { ...planned[0]!, shardDir },
    });
    const envOut = readFileSync(join(shardDir, "run.env"), "utf8");
    expect(envOut).toContain(`MIDGARD_ISOLATED_CHAIN_RUN_DIR=${shardDir}`);
    expect(envOut).toContain(
      `MIDGARD_ISOLATED_CHAIN_OGMIOS_PORT=${planned[0]!.ogmiosPort}`,
    );
    for (const [k, v] of Object.entries(SHARDED_POSTGRES_TUNING)) {
      expect(envOut).toContain(`${k}=${v}`);
    }
    const cfgOut = JSON.parse(
      readFileSync(join(shardDir, "config/config.json"), "utf8"),
    ) as Record<string, string>;
    expect(cfgOut.ShelleyGenesisFile).toBe(
      join(shardDir, "genesis/shelley-genesis.json"),
    );
    const overlayOut = readFileSync(
      join(shardDir, "compose.host-paths.json"),
      "utf8",
    );
    expect(overlayOut).toContain(`${shardDir}/genesis:${shardDir}/genesis:ro`);
    expect(overlayOut).not.toContain("/tpl/dir");
  });

  it("allocates template and shard ports strictly above worktree-identity offsets with zero cross-worktree overlap", () => {
    const items: ShardWorkItem[] = Array.from({ length: 12 }, (_, i) => ({
      name: `fam_${i}`,
      forcedInvalid: false,
      userEvents: 0,
      historyBlocks: 0,
      weightSec: 45,
    }));
    const assignments = packShardsLpt(items, 12);
    const seen = new Set<number>();
    for (const portOffset of [0, 10, 20, 110, 990]) {
      const tpl = planTemplatePorts(portOffset);
      expect(tpl.ogmiosPort).toBeGreaterThanOrEqual(
        2337 + SHARDED_PORT_BASE_OFFSET,
      );
      expect(tpl.kupoPort).toBeGreaterThanOrEqual(
        2442 + SHARDED_PORT_BASE_OFFSET,
      );
      expect(tpl.postgresPort).toBeGreaterThanOrEqual(
        5544 + SHARDED_PORT_BASE_OFFSET,
      );
      const planned = planShards({
        baseDir: "/var/tmp/wj-ports",
        assignments,
        worktreeHash: portOffset === 0 ? undefined : `wt${portOffset}`,
        portOffset,
        runTag: "42",
      });
      const blockPorts = [
        tpl.ogmiosPort,
        tpl.kupoPort,
        tpl.postgresPort,
        ...planned.flatMap((s) => [s.ogmiosPort, s.kupoPort, s.postgresPort]),
      ];
      for (const port of blockPorts) {
        expect(port).toBeLessThan(32_768);
        expect(seen.has(port)).toBe(false);
        seen.add(port);
      }
    }
    expect(() =>
      validateShardBaseDir(`/${"a".repeat(70)}`, 1, "123456"),
    ).toThrow(/sun_path limit/u);
  });

  it("maps transitionTrace to transition-trace/result.json and collects shard results accurately", () => {
    const shardDir = scratch();
    expect(shardFamilyResultPath(shardDir, "transitionTrace")).toBe(
      join(shardDir, "work/journeys/transition-trace/result.json"),
    );
    expect(shardFamilyResultPath(shardDir, "invalidSignature")).toBe(
      join(shardDir, "work/journeys/invalidSignature/result.json"),
    );
    expect(
      shardFamilyResultPath(shardDir, FORCED_INVALID_MARKED_VALID_CATEGORY),
    ).toBe(
      join(shardDir, "work/journeys/forced-invalid-marked-valid/result.json"),
    );

    const ttDir = join(shardDir, "work/journeys/transition-trace");
    mkdirSync(ttDir, { recursive: true });
    writeFileSync(
      join(ttDir, "result.json"),
      JSON.stringify({ status: "passed", durationMs: 12_345 }),
    );
    const [planned] = planShards({
      baseDir: "/var/tmp/wj-collect",
      assignments: packShardsLpt(
        [
          {
            name: "transitionTrace",
            forcedInvalid: false,
            userEvents: 0,
            historyBlocks: 0,
            weightSec: 45,
          },
        ],
        1,
      ),
      portOffset: 0,
      runTag: "7",
    });
    const collected = collectShardFamilyResults([
      { shard: { ...planned!, shardDir }, code: 0 },
    ]);
    expect(collected).toEqual([
      {
        shard: 0,
        family: "transitionTrace",
        status: "passed",
        durationMs: 12_345,
      },
    ]);
  });

  it("configures forced-only shards explicitly without passing empty categories to normal shards", () => {
    const forcedEnv = buildShardProcessEnv({
      shard: {
        shardDir: "/var/tmp/wj/s0",
        categories: [],
        includeForcedInvalid: true,
      },
      blueprintPath: "/repo/plutus.json",
      baseEnv: {},
    });
    expect(forcedEnv.MIDGARD_WATCHER_JOURNEY_FORCED_ONLY).toBe("true");
    expect(forcedEnv.MIDGARD_WATCHER_JOURNEY_INCLUDE_FORCED_INVALID).toBe(
      "true",
    );
    expect(forcedEnv.MIDGARD_WATCHER_JOURNEY_CATEGORIES).toBe("");

    const regularEnv = buildShardProcessEnv({
      shard: {
        shardDir: "/var/tmp/wj/s1",
        categories: ["invalidSignature", "doubleSpend"],
        includeForcedInvalid: false,
      },
      blueprintPath: "/repo/plutus.json",
      baseEnv: { MIDGARD_WATCHER_JOURNEY_FORCED_ONLY: "true" },
    });
    expect(regularEnv.MIDGARD_WATCHER_JOURNEY_FORCED_ONLY).toBeUndefined();
    expect(regularEnv.MIDGARD_WATCHER_JOURNEY_INCLUDE_FORCED_INVALID).toBe(
      "false",
    );
    expect(regularEnv.MIDGARD_WATCHER_JOURNEY_CATEGORIES).toBe(
      "invalidSignature,doubleSpend",
    );
  });

  it("invalidates the watcher template cache key when the native transport binary changes", () => {
    const dir = scratch();
    const toolsRoot = join(dir, "tools");
    const isolatedScripts = join(dir, "scripts");
    mkdirSync(join(toolsRoot, "devnet/preprod"), { recursive: true });
    mkdirSync(isolatedScripts, { recursive: true });
    const blueprintPath = join(dir, "plutus.json");
    const transportBinaryPath = join(dir, "midgard-l1-node-transport");
    writeFileSync(blueprintPath, '{"validators":[]}');
    writeFileSync(join(toolsRoot, "devnet/preprod/configuration.json"), "{}");
    writeFileSync(join(toolsRoot, "devnet/preprod/funding-policy.json"), "{}");
    writeFileSync(
      join(isolatedScripts, "common.sh"),
      'ISOLATED_CHAIN_CARDANO_NODE_IMAGE="node:1"\n',
    );
    writeFileSync(transportBinaryPath, "binary-v1");

    const key1 = computeTemplateCacheKey({
      toolsRoot,
      isolatedScripts,
      blueprintPath,
      transportBinaryPath,
    });
    writeFileSync(transportBinaryPath, "binary-v2");
    const key2 = computeTemplateCacheKey({
      toolsRoot,
      isolatedScripts,
      blueprintPath,
      transportBinaryPath,
    });
    expect(key1).toMatch(/^[0-9a-f]{24}$/u);
    expect(key2).not.toBe(key1);
  });
});
