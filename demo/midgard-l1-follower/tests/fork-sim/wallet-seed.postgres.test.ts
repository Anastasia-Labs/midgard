import { afterAll } from "vitest";

import { openPostgresFactStore } from "../../src/index.js";
import type { ForkRunOptions } from "../../src/testing/index.js";
import { testDatabases } from "../support/postgres.js";
import { registerWalletSeedForkSimSuite } from "../support/wallet-seed-fork-sim.js";

const POSTGRES_RUNS = Number(process.env.L1_FORK_SIM_POSTGRES_RUNS ?? "20");

const databases = testDatabases();

afterAll(async () => {
  await databases.dropAll();
});

const openPostgres: ForkRunOptions["open"] = async (optionsFor) => {
  const database = await databases.reuse();
  return openPostgresFactStore({
    ...optionsFor("postgres"),
    connection: { connectionString: database.url },
  });
};

registerWalletSeedForkSimSuite({
  name: "postgres",
  open: openPostgres,
  runs: POSTGRES_RUNS,
});
