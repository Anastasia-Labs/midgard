import { buildDifferentialScenarios } from "./adversarial-fuzz.differential.js";
import {
  filterAdversarialScenarios,
  registerAdversarialFuzzSuite,
} from "./adversarial-fuzz.suite-runner.js";

registerAdversarialFuzzSuite(
  "cross-stack adversarial fuzzing: differential oracle (mg-challenger -> Plutarch V3 -> PV11 Emulator)",
  (config) => [
    {
      name: "proves unconstrained differential oracle mutations (CBOR, semantic, block, and benign)",
      label: "differential oracle",
      timeoutMs: 1_200_000,
      scenarios: filterAdversarialScenarios(
        config.familyFilter,
        buildDifferentialScenarios(config.seed ^ 0x2222_3333, 16),
      ),
    },
  ],
);
