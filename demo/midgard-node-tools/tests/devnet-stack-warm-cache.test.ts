import { EventEmitter } from "node:events";
import {
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { Command } from "commander";
import { afterEach, describe, expect, it } from "vitest";

import {
  type ControllerChild,
  registerUp,
  type Spawner,
  type UpDeps,
  type UpOptions,
} from "../src/devnet-stack/fresh-controller.js";
import { Journey, runScenario } from "../src/devnet-stack/journey.js";
import { makeLayout, servicePorts } from "../src/devnet-stack/layout.js";
import type { HubOracleOneShot } from "../src/devnet-stack/node-env.js";
import {
  computeWarmCacheKey,
  evaluateWarmSnapshotHorizon,
  readValidWarmSnapshot,
  rewriteJournalPaths,
  rewriteRunEnvText,
  shouldCaptureWarmSnapshot,
  WARM_CACHE_SCHEMA_VERSION,
} from "../src/devnet-stack/warm-cache.js";
import {
  exited,
  fakeContext,
  json,
  makeJourney,
  removeFakeContexts,
} from "./devnet-stack-journey.fixtures.js";

const dirs: string[] = [];
const scratch = () => {
  const dir = mkdtempSync(join(tmpdir(), "devnet-warm-cache-"));
  dirs.push(dir);
  return dir;
};

afterEach(() => {
  removeFakeContexts();
  for (const dir of dirs.splice(0))
    rmSync(dir, { recursive: true, force: true });
});

describe("warm snapshot cache key and forecast horizon", () => {
  it("computes a stable key sensitive to topology and consensus inputs", () => {
    const layout = makeLayout("/runs/sample");
    const inputs = {
      layout,
      furtherNodes: 0,
      committeeSize: 2,
      daBackend: { scheme: "committee-v1" },
      env: {},
    } as const;
    const base = computeWarmCacheKey(inputs);
    const same = computeWarmCacheKey(inputs);
    const withFurther = computeWarmCacheKey({ ...inputs, furtherNodes: 1 });
    const withCommittee7 = computeWarmCacheKey({ ...inputs, committeeSize: 7 });
    expect(base).toMatch(/^[0-9a-f]{24}$/u);
    expect(same).toBe(base);
    expect(withFurther).not.toBe(base);
    expect(withCommittee7).not.toBe(base);
  });

  it("enforces the 3k/f forecast horizon with 50% safety headroom", () => {
    const start = Date.parse("2026-10-01T00:00:00Z");
    const genesis = {
      systemStart: "2026-10-01T00:00:00Z",
      slotLength: 1,
      securityParam: 2160,
      activeSlotsCoeff: 0.5,
    };
    // 3k / f = 12,960 slots -> maxGapSlots = 6,480
    const fresh = evaluateWarmSnapshotHorizon(genesis, 100, start + 1_000_000);
    expect(fresh.stabilityWindowSlots).toBe(12_960);
    expect(fresh.maxGapSlots).toBe(6_480);
    expect(fresh.usable).toBe(true);

    const stale = evaluateWarmSnapshotHorizon(
      genesis,
      100,
      start + (100 + 6_481) * 1_000,
    );
    expect(stale.usable).toBe(false);

    const futureTip = evaluateWarmSnapshotHorizon(genesis, 500, start + 10_000);
    expect(futureTip.usable).toBe(false);
  });

  it("validates snapshot directory presence, key match, and horizon", () => {
    const dir = scratch();
    mkdirSync(join(dir, "genesis"), { recursive: true });
    mkdirSync(join(dir, "deploymentInfo"), { recursive: true });
    const startMs = Date.parse("2026-10-01T00:00:00Z");
    writeFileSync(
      join(dir, "genesis/shelley-genesis.json"),
      JSON.stringify({
        systemStart: "2026-10-01T00:00:00Z",
        slotLength: 1,
        securityParam: 2160,
        activeSlotsCoeff: 0.5,
      }),
    );
    writeFileSync(
      join(dir, "deploymentInfo/contract-deployment-info.json"),
      "{}",
    );
    writeFileSync(join(dir, "run.env"), "MIDGARD_ISOLATED_CHAIN_RUN_ID=a\n");
    writeFileSync(
      join(dir, "warm-snapshot.json"),
      JSON.stringify({
        schemaVersion: WARM_CACHE_SCHEMA_VERSION,
        cacheKey: "abcd1234",
        templateRunDir: "/tpl/run",
        tipSlot: 50,
        capturedAtMs: startMs + 50_000,
        postgresImage: "postgres:15.15-alpine",
      }),
    );
    expect(
      readValidWarmSnapshot(dir, "abcd1234", startMs + 100_000)?.gapSlots,
    ).toBe(50);
    expect(readValidWarmSnapshot(dir, "wrongkey", startMs + 100_000)).toBe(
      undefined,
    );
    expect(readValidWarmSnapshot(dir, "abcd1234", startMs + 10_000_000)).toBe(
      undefined,
    );
  });

  it("rewrites run.env and journal paths cleanly when cloning", () => {
    const templateEnv = [
      "MIDGARD_ISOLATED_CHAIN_RUN_ID=old",
      "MIDGARD_ISOLATED_CHAIN_RUN_DIR=/old/run",
      "MIDGARD_ISOLATED_CHAIN_COMPOSE_PROJECT=midgard_isolated_chain_old",
      "MIDGARD_ISOLATED_CHAIN_OGMIOS_PORT=2337",
      "MIDGARD_ISOLATED_CHAIN_KUPO_PORT=2442",
      "MIDGARD_ISOLATED_CHAIN_POSTGRES_PORT=5544",
      "MIDGARD_ISOLATED_CHAIN_POSTGRES_DATABASE=midgard_isolated_chain_old",
      "MIDGARD_ISOLATED_CHAIN_POSTGRES_PASSWORD=secret",
    ].join("\n");
    const rewritten = rewriteRunEnvText(templateEnv, {
      runId: "fresh",
      runDir: "/new/run",
      composeProject: "midgard_isolated_chain_fresh",
      ogmiosPort: 2357,
      kupoPort: 2462,
      postgresPort: 5564,
    });
    expect(rewritten).toContain("MIDGARD_ISOLATED_CHAIN_RUN_DIR=/new/run");
    expect(rewritten).toContain("MIDGARD_ISOLATED_CHAIN_OGMIOS_PORT=2357");
    expect(rewritten).toContain(
      "MIDGARD_ISOLATED_CHAIN_POSTGRES_DATABASE=midgard_isolated_chain_old",
    );
    expect(rewritten).toContain(
      "MIDGARD_ISOLATED_CHAIN_POSTGRES_PASSWORD=secret",
    );

    const dir = scratch();
    const journalPath = join(dir, "journal.json");
    writeFileSync(
      journalPath,
      JSON.stringify({
        entries: {
          funding: { signedTx: "/old/run/stack/work/funding.signed" },
          other: { path: "/other/run/file" },
        },
      }),
    );
    rewriteJournalPaths(journalPath, "/old/run", "/new/run");
    const parsed = JSON.parse(readFileSync(journalPath, "utf8")) as {
      entries: { funding: { signedTx: string }; other: { path: string } };
    };
    expect(parsed.entries.funding.signedTx).toBe(
      "/new/run/stack/work/funding.signed",
    );
    expect(parsed.entries.other.path).toBe("/other/run/file");

    const runStatePath = join(dir, "deployment-run-state.json");
    writeFileSync(
      runStatePath,
      JSON.stringify({
        identity: {
          manifestPath: "/old/run/deploymentInfo/contract-deployment-info.json",
        },
      }),
    );
    rewriteJournalPaths(runStatePath, "/old/run", "/new/run");
    const rewrittenState = JSON.parse(readFileSync(runStatePath, "utf8")) as {
      identity: { manifestPath: string };
    };
    expect(rewrittenState.identity.manifestPath).toBe(
      "/new/run/deploymentInfo/contract-deployment-info.json",
    );
  });

  it("refuses to capture a warm snapshot for resumed or already-restored runs", () => {
    expect(
      shouldCaptureWarmSnapshot({
        cacheKey: "abcd1234",
        isFreshRun: true,
        warmRestored: false,
      }),
    ).toBe(true);
    expect(
      shouldCaptureWarmSnapshot({
        cacheKey: "abcd1234",
        isFreshRun: false,
        warmRestored: false,
      }),
    ).toBe(false);
    expect(
      shouldCaptureWarmSnapshot({
        cacheKey: "abcd1234",
        isFreshRun: true,
        warmRestored: true,
      }),
    ).toBe(false);
    expect(
      shouldCaptureWarmSnapshot({
        cacheKey: undefined,
        isFreshRun: true,
        warmRestored: false,
      }),
    ).toBe(false);
  });
});

describe("registerUp --stable-window and --warm-cache", () => {
  const parse = async (args: readonly string[]) => {
    const dir = scratch();
    const wired: UpOptions[] = [];
    const program = new Command().exitOverride();
    const spawner: Spawner = () => {
      const child = new EventEmitter();
      setImmediate(() => child.emit("exit", 0, null));
      return Object.assign(child, {
        kill: () => true,
      }) as unknown as ControllerChild;
    };
    registerUp(
      program,
      (options) => {
        wired.push(options);
        const deps: UpDeps = {
          codeStamp: () => "stamp",
          validateEnvironment: async () => {},
          pendingBuild: async () => [],
          buildEverything: async () => {},
          buildLockPath: join(dir, "b.lock"),
          lockPath: join(dir, "c.lock"),
          runUsers: () => [],
          runningSupervisor: () => undefined,
          stopSupervisor: async () => {},
          sweepOrphans: async () => {},
          requireFreshDists: () => {},
          resume: async () => {},
        };
        return {
          deps,
          launch: {
            execPath: "/usr/bin/node",
            execArgv: [],
            argv: ["/usr/bin/node", "/repo/dist/devnet-stack.js", ...args],
            env: {},
            spawner,
            signals: new EventEmitter(),
          },
        };
      },
      () => {},
    );
    await program.parseAsync(args, { from: "user" });
    return wired[0]!;
  };

  it("parses --stable-window and --warm-cache and rejects invalid windows", async () => {
    const parsed = await parse([
      "up",
      "--run-dir",
      "/runs/p1",
      "--no-build",
      "--stable-window",
      "5",
      "--warm-cache",
    ]);
    expect(parsed).toEqual({
      runDir: "/runs/p1",
      build: false,
      readyTimeoutMs: 1_200_000,
      stableWindowMs: 5_000,
      warmCache: true,
    });
    await expect(
      parse([
        "up",
        "--run-dir",
        "/runs/p1",
        "--no-build",
        "--stable-window",
        "-1",
      ]),
    ).rejects.toThrow(/--stable-window/);
  });
});

describe("pre-pr journey mode", () => {
  it("refuses switching modes even when the first phase was interrupted", async () => {
    const context = fakeContext();
    const start = () =>
      makeJourney(context, {
        fetch: async () => json(200, {}),
        deadlines: { drainMs: 0 },
      }).journey;
    await expect(
      runScenario(start(), { idleMs: 0, mode: "pre-pr" }),
    ).rejects.toThrow(/unknown test asset/);
    await expect(runScenario(start(), { idleMs: 0 })).rejects.toThrow(
      /pre-pr.*full/,
    );
  });

  it("checks public retained-DA readiness and rejects invalid or refunded withdrawals before payout", async () => {
    const context = fakeContext();
    let seq = 0;
    let sawWaitPaidOut = false;
    const readyUrls: string[] = [];
    let withdrawal: { status: string; validity: string | null } = {
      status: "projected",
      validity: "IncorrectWithdrawalValue",
    };
    const assets = ["tALPHA", "tBETA", "tGAMMA"].map((label, index) => ({
      policyId: `${index + 1}${index + 1}`.repeat(28),
      assetNameHex: Buffer.from(label, "utf8").toString("hex"),
      label,
    }));
    const journey: Journey = new Journey(
      context,
      {} as HubOracleOneShot,
      assets,
      {
        sleep: async () => {},
        pollMs: 0,
        retryInitialMs: 1,
        retryMaxMs: 2,
        log: () => {},
        runCli: async (request) => {
          seq += 1;
          if (request.args[0] === "deposit") {
            return exited(0, {
              kind: "Deposit",
              submissionId: request.submissionId,
              eventId: `dep-${seq}`,
              admissionTxHash: `tx-dep-${seq}`,
              slot: seq,
              attempts: 1,
            });
          }
          if (request.args[0] === "submit-l2-transfer") {
            return exited(0, {
              txId: `tx-xfer-${seq}`,
              selectedInputs: [`in-${seq}#0`],
            });
          }
          if (request.args[0] === "utxos") {
            const alpha = journey.l2Unit("tALPHA");
            const gamma = journey.l2Unit("tGAMMA");
            return exited(0, {
              utxos: [
                {
                  txHash: "aa".repeat(32),
                  outputIndex: 0,
                  assets: { lovelace: "500000000", [alpha]: "5000" },
                },
                {
                  txHash: "bb".repeat(32),
                  outputIndex: 0,
                  assets: { lovelace: "400000000", [gamma]: "4000" },
                },
                {
                  txHash: "cc".repeat(32),
                  outputIndex: 0,
                  assets: { lovelace: "300000000" },
                },
              ],
            });
          }
          if (request.args[0] === "withdraw") {
            return exited(0, {
              kind: "Withdrawal",
              submissionId: request.submissionId,
              eventId: `wd-${seq}`,
              admissionTxHash: `tx-wd-${seq}`,
              slot: seq,
              attempts: 1,
            });
          }
          return exited(0, {});
        },
        fetch: (async (url: string) => {
          if (url.includes("/deposit-status"))
            return json(200, {
              status: "projected",
              projectedHeaderHash: "dd".repeat(32),
            });
          if (url.includes("/tx-status"))
            return json(200, { status: "committed" });
          if (url.includes("/withdrawal-status")) return json(200, withdrawal);
          if (url.includes("/readyz")) {
            readyUrls.push(url);
            return json(200, { ready: true });
          }
          if (url.includes("/matches/")) {
            sawWaitPaidOut = true;
            return json(200, []);
          }
          return json(200, {});
        }) as unknown as typeof globalThis.fetch,
        deadlines: {
          submitMs: 5_000,
          depositCreditedMs: 5_000,
          txAcceptedMs: 5_000,
          txCommittedMs: 5_000,
          readMs: 5_000,
          readyMs: 5_000,
          payoutMs: 5_000,
          payoutVisibleMs: 5_000,
          drainMs: 5_000,
          settlementErrorMs: 5_000,
        },
      },
    );

    const resume = () => runScenario(journey, { idleMs: 0, mode: "pre-pr" });
    await expect(resume()).rejects.toThrow(/IncorrectWithdrawalValue/);
    withdrawal = { status: "refunded", validity: null };
    await expect(resume()).rejects.toThrow(/refunded/);
    withdrawal = { status: "awaiting", validity: null };
    readyUrls.length = 0;
    await resume();
    expect(readyUrls).toContain(
      `http://127.0.0.1:${servicePorts(context.run).publicRetainedDaHealth}/readyz`,
    );
    expect(journey.deposits()).toHaveLength(1);
    expect(journey.transfers()).toHaveLength(8);
    expect(journey.withdrawals()).toHaveLength(1);
    expect(sawWaitPaidOut).toBe(false);
    expect(journey.journal.get("phase:pre-pr-verify")).toBe("done");
    expect(journey.journal.get("phase:final-drain")).toBeUndefined();
    const restarted = new Journey(context, {} as HubOracleOneShot, assets, {
      log: () => {},
    });
    await runScenario(restarted, { idleMs: 0, mode: "pre-pr" });
  });
});
