import {
  buildCrashRestartScenarios,
  buildMultiBlockChainScenarios,
} from "./adversarial-fuzz.multiblock.js";
import {
  filterAdversarialScenarios,
  registerAdversarialFuzzSuite,
} from "./adversarial-fuzz.suite-runner.js";

registerAdversarialFuzzSuite(
  "cross-stack adversarial fuzzing: multi-block & crash/restart (mg-challenger -> Plutarch V3 -> PV11 Emulator)",
  (config) => [
    {
      name: "proves multi-block chains with live cross-block replay, non-tail peeling, and mid-proof crash/restarts",
      label: "multi-block & restart",
      timeoutMs: 1_200_000,
      scenarios: filterAdversarialScenarios(config.familyFilter, [
        ...buildMultiBlockChainScenarios(config.seed ^ 0x8888_9999),
        ...buildCrashRestartScenarios(config.seed ^ 0x9999_aaaa),
      ]),
    },
  ],
);
