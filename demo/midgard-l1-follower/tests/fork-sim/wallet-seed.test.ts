import { describe, expect, it } from "vitest";

import { rewindFaults } from "../../src/store/fact-store.js";
import {
  type ForkRunOptions,
  openSqlite,
  runForkScenario,
  type SeedStats,
} from "../../src/testing/index.js";
import { zeroSeedStats } from "../../src/testing/wallet-seed-run.js";
import { SIM_K } from "../support/fork-sim.js";
import {
  addWalletSeedTotals,
  registerWalletSeedForkSimSuite,
  seedOnce,
  WALLET_SEED,
  WALLET_SEED_CORPUS,
  WALLET_SEED_PROJECTIONS,
} from "../support/wallet-seed-fork-sim.js";

const RUNS = Number(process.env.L1_FORK_SIM_RUNS ?? "200");

const runCorpus = async (
  options: Partial<ForkRunOptions>,
): Promise<{ failures: string[]; totals: SeedStats }> => {
  const failures: string[] = [];
  const totals = zeroSeedStats();
  for (const { name, scenario } of WALLET_SEED_CORPUS) {
    const outcome = await runForkScenario(scenario, {
      open: openSqlite,
      k: SIM_K,
      projections: WALLET_SEED_PROJECTIONS,
      walletSeed: WALLET_SEED,
      ...options,
    });
    if (!outcome.ok) failures.push(`${name}: ${outcome.reason}`);
    else addWalletSeedTotals(totals, outcome.stats);
  }
  return { failures, totals };
};

registerWalletSeedForkSimSuite({
  name: "sqlite",
  open: openSqlite,
  runs: RUNS,
});

describe("LSQ wallet seed red checks (SQLite)", () => {
  it("leaves a phantom post-origin wallet output when a rewind keeps seed rows above its target", async () => {
    const { failures } = await runCorpus({
      prepare: (store) =>
        rewindFaults.set(store, "keep_seed_rows_above_target"),
    });
    expect(failures.length).toBeGreaterThan(0);
    // The orphaned tx's output to the added wallet stays live after the
    // rewind and the re-seed, though the ledger no longer has it.
    expect(failures[0]).toMatch(
      /wallet output [0-9a-f]+ is live in the store but not in the ledger/u,
    );
    console.info(
      `keep_seed_rows_above_target: ${failures.length}/${WALLET_SEED_CORPUS.length} fail; first: ${failures[0]}`,
    );
  });

  it("fails when the seed is not owed again after a rewind below its point", async () => {
    const { failures } = await runCorpus({
      walletSeed: { ...WALLET_SEED, seeder: seedOnce },
    });
    expect(failures.length).toBeGreaterThan(0);
    console.info(
      `seed once: ${failures.length}/${WALLET_SEED_CORPUS.length} fail; first: ${failures[0]}`,
    );
  });

  it("fails when the seed never runs (pre-origin wallet UTxOs missing)", async () => {
    const outcome = await runForkScenario(WALLET_SEED_CORPUS[0]!.scenario, {
      open: openSqlite,
      k: SIM_K,
      projections: WALLET_SEED_PROJECTIONS,
      walletSeed: {
        ...WALLET_SEED,
        seeder: () => ({
          owed: () => [],
          ready: () => true,
          status: () => ({ kind: "ready" }),
          addWallets: () => undefined,
          step: async () => Promise.resolve({ kind: "ready" }),
          close: () => undefined,
        }),
      },
    });
    expect(outcome.ok).toBe(false);
    expect(!outcome.ok && outcome.reason).toContain(
      "is in the ledger but not live in the store",
    );
  });
});
