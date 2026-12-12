import { midgardSourceEnvironments } from "@al-ft/midgard-test-support/vitest";
import { defineConfig } from "vitest/config";

export default defineConfig({
  environments: midgardSourceEnvironments(),
  test: {
    include: ["./tests/**/*.test.ts"],
    testTimeout: 60_000,
    hookTimeout: 120_000,
  },
});
