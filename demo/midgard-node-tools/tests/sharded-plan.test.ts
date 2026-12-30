import {
  existsSync,
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";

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
  SHARDED_POSTGRES_TUNING,
  shardFamilyResultPath,
  type ShardWorkItem,
  validateShardBaseDir,
} from "../devnet/watcher-journeys/sharded-plan.js";
import {
  collectShardFamilyResults,
  computeTemplateCacheKey,
  createShardProcesses,
} from "../devnet/watcher-journeys/sharded-runtime.js";
import { furtherNodePorts, servicePorts } from "../src/devnet-stack/layout.js";
import { computeWarmCacheKey } from "../src/devnet-stack/warm-cache.js";

const oneFamilyPerShard = (count: number) =>
  packShardsLpt(
    Array.from({ length: count }, (_, i) => ({
      name: `family_${i}`,
      forcedInvalid: i === 0,
      userEvents: 0,
      historyBlocks: 0,
      weightSec: 45,
    })),
    count,
  );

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
    expect(() =>
      validateShardBaseDir(`/${"a".repeat(70)}`, 1, "123456"),
    ).toThrow(/sun_path limit/u);
  });

  it("plans non-overlapping ports and rewrites cloned shard files", () => {
    const planned = planShards({
      baseDir: "/var/tmp/wj-test",
      assignments: oneFamilyPerShard(2),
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

  it("keeps every template and all 52 shards disjoint from every worktree and ordinary service", () => {
    const offsets = Array.from({ length: 100 }, (_, i) => i * 10);
    const ordinary = new Set<number>();
    for (const portOffset of offsets) {
      const env = {
        portOffset,
        ogmiosPort: 2337 + portOffset,
        kupoPort: 2442 + portOffset,
        postgresPort: 5544 + portOffset,
      };
      const ports = servicePorts(env, 7, 16);
      for (const port of [
        env.ogmiosPort,
        env.kupoPort,
        env.postgresPort,
        ...Object.values(ports),
      ])
        if (typeof port === "number") ordinary.add(port);
      for (let i = 0; i < 7; i++) {
        ordinary.add(ports.committeeApi(i));
        ordinary.add(ports.committeeLibp2p(i));
      }
      for (let node = 2; node <= 17; node++)
        for (const port of Object.values(furtherNodePorts(env, node)))
          ordinary.add(port);
    }
    const assignments = oneFamilyPerShard(52);
    const allocated = offsets
      .flatMap((portOffset) => [
        planTemplatePorts(portOffset),
        ...planShards({
          baseDir: "/var/tmp/wj-ports",
          assignments,
          portOffset,
          runTag: "42",
        }),
      ])
      .flatMap((s) => [s.ogmiosPort, s.kupoPort, s.postgresPort]);
    expect(new Set(allocated).size).toBe(100 * 53 * 3);
    expect(allocated.filter((port) => ordinary.has(port))).toEqual([]);
    expect(Math.min(...allocated)).toBeGreaterThan(1023);
    expect(Math.max(...allocated)).toBeLessThan(32_768);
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
      JSON.stringify({ status: "passed" }),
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

  it("stops queued boots and waits for the running shells before returning a failure", async () => {
    const root = scratch();
    const scripts = join(root, "devnet/isolated-chain/scripts");
    mkdirSync(scripts, { recursive: true });
    writeFileSync(
      join(scripts, "up.sh"),
      `
      case "$1" in
        */s0) while [ ! -e ready ]; do sleep 0.01; done; exit 42 ;;
        */s1) trap 'touch stopped; exit 0' TERM; touch ready ;;
      esac
      sleep 10
    `,
    );
    const shards = planShards({
      baseDir: "/var/tmp/wj",
      assignments: oneFamilyPerShard(5),
      portOffset: 0,
      runTag: "1",
    });
    const started: number[] = [];
    const processes = createShardProcesses(root);
    await expect(
      processes.boot(shards, (shard) => {
        started.push(shard.index);
      }),
    ).rejects.toThrow(/s0.*42/);
    expect(started).toEqual([0, 1, 2, 3]);
    expect(existsSync(join(root, "stopped"))).toBe(true);
    const missing = createShardProcesses(join(root, "missing"));
    expect((await missing.runShard(shards[0]!, "plutus.json")).code).not.toBe(
      0,
    );
  });

  it("invalidates both caches for producers and only watcher templates for transport changes", () => {
    const repoRoot = scratch();
    const toolsRoot = join(repoRoot, "demo/midgard-node-tools");
    const isolatedScripts = join(toolsRoot, "devnet/isolated-chain/scripts");
    const blueprintPath = join(repoRoot, "onchain/plutarch/plutus.json");
    const transportBinaryPath = join(repoRoot, "transport");
    const write = (path: string, value: string) => {
      mkdirSync(dirname(path), { recursive: true });
      writeFileSync(path, value);
    };
    write(blueprintPath, '{"validators":[]}');
    write(blueprintPath + ".deployment.json", "{}");
    write(join(toolsRoot, "devnet/preprod/configuration.json"), "{}");
    write(join(toolsRoot, "devnet/preprod/funding-policy.json"), "{}");
    write(
      join(isolatedScripts, "common.sh"),
      'ISOLATED_CHAIN_CARDANO_NODE_IMAGE="node:1"',
    );
    write(transportBinaryPath, "binary-v1");
    const keys = () => ({
      template: computeTemplateCacheKey({
        toolsRoot,
        isolatedScripts,
        blueprintPath,
        transportBinaryPath,
      }),
      stack: computeWarmCacheKey({
        layout: { repoRoot, toolsRoot, isolatedChainScripts: isolatedScripts },
        furtherNodes: 0,
        committeeSize: 2,
        daBackend: { scheme: "committee-v1" },
        env: {},
      }),
    });
    const initial = keys();
    expect(initial.template).toMatch(/^[0-9a-f]{24}$/u);
    write(join(toolsRoot, "src/devnet-stack/journey-scenario.ts"), "unrelated");
    expect(keys()).toEqual(initial);
    write(transportBinaryPath, "binary-v2");
    const updated = keys();
    expect(updated.template).not.toBe(initial.template);
    expect(updated.stack).toBe(initial.stack);
    for (const path of [
      join(isolatedScripts, "nested/generate.sh"),
      join(toolsRoot, "src/devnet-stack/funding.ts"),
      join(toolsRoot, "src/devnet-stack/funding-budget.ts"),
      join(toolsRoot, "src/devnet-stack/deploy.ts"),
      join(toolsRoot, "src/devnet-stack/chain.ts"),
      join(toolsRoot, "src/devnet-stack/reserve-float-chain.ts"),
      join(
        toolsRoot,
        "../mg-sequencer/src/index.commands-reference-scripts.ts",
      ),
      join(
        toolsRoot,
        "../mg-sequencer/src/transactions/reference-publication.publish-reference-scripts.ts",
      ),
    ]) {
      write(path, "original");
      const before = keys();
      write(path, "changed");
      const after = keys();
      expect(after.template, path).not.toBe(before.template);
      expect(after.stack, path).not.toBe(before.stack);
    }
  });
});
