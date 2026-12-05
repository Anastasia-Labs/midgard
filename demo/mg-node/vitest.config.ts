import { midgardSourceEnvironments } from "@al-ft/midgard-test-support/vitest";
import { defineConfig } from "vitest/config";

export default defineConfig({
  environments: midgardSourceEnvironments(),
  test: {
    environment: "node",
    include: ["tests/**/*.test.ts"],
  },
});
