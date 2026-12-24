import path from "node:path";

import {
  blueprintStampGlobalSetup,
  midgardSourceEnvironments,
} from "@al-ft/midgard-test-support/vitest";
import { defineConfig } from "vitest/config";

export default defineConfig({
  test: {
    // Refuses the run when onchain/plutarch/plutus.json is stale.
    globalSetup: [blueprintStampGlobalSetup],
    reporters: "verbose",
    include: ["./tests/**/*.test.{ts,tsx}"],
  },
  resolve: {
    alias: {
      "@": path.resolve(__dirname, "./src"),
    },
  },
  environments: midgardSourceEnvironments(),
});
