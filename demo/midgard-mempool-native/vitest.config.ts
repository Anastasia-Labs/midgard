import { defineConfig } from "vitest/config";

const midgardSourceResolve = () => ({
  conditions: ["midgard-source", "node", "development|production"],
});

export default defineConfig({
  test: {
    include: ["./tests/**/*.test.ts"],
    fileParallelism: false,
    testTimeout: 120_000,
    hookTimeout: 120_000,
  },
  environments: {
    ssr: { resolve: midgardSourceResolve() },
    __vitest__: { resolve: midgardSourceResolve() },
  },
});
