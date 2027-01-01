import { defineConfig } from "vitest/config";

const midgardSourceResolve = () => ({
  conditions: ["midgard-source", "node", "development|production"],
});

const rawCap = Number(process.env.MIDGARD_TEST_MAX_FORKS ?? "");
const MAX_FORKS =
  Number.isInteger(rawCap) && rawCap >= 1 ? Math.min(4, rawCap) : 4;

export default defineConfig({
  test: {
    include: ["./tests/**/*.test.ts"],
    pool: "forks",
    isolate: false,
    maxWorkers: MAX_FORKS,
    execArgv: ["--max-old-space-size=2048"],
    testTimeout: 60_000,
    hookTimeout: 120_000,
  },
  environments: {
    ssr: { resolve: midgardSourceResolve() },
    __vitest__: { resolve: midgardSourceResolve() },
  },
});
