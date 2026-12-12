import { defineConfig } from "vitest/config";

const midgardSourceResolve = () => ({
  conditions: ["midgard-source", "node", "development|production"],
});

// Dedicated-NVMe wall-clock throughput & p99 latency benchmarks. Kept outside
// default `pnpm test` because sub-15ms fdatasync p99 bounds depend on
// unobstructed host SSD I/O.
export default defineConfig({
  test: {
    reporters: "verbose",
    include: ["./bench/**/*.bench.test.ts"],
    fileParallelism: false,
    testTimeout: 120_000,
    hookTimeout: 120_000,
  },
  environments: {
    ssr: { resolve: midgardSourceResolve() },
    __vitest__: { resolve: midgardSourceResolve() },
  },
});
