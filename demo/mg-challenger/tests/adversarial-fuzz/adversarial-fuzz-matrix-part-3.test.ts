import { buildFullSinglePartyMatrix } from "./adversarial-fuzz.registry.js";
import {
  filterAdversarialScenarios,
  registerAdversarialFuzzSuite,
} from "./adversarial-fuzz.suite-runner.js";

registerAdversarialFuzzSuite(
  "cross-stack adversarial fuzzing: 51-family matrix part 3 (mg-challenger -> Plutarch V3 -> PV11 Emulator)",
  (config) => {
    const fullMatrix = buildFullSinglePartyMatrix(config.seed, null);
    const part3 = filterAdversarialScenarios(
      config.familyFilter,
      fullMatrix.filter((_, index) => index % 3 === 2),
    );
    return [
      {
        name: "covers part 3 of the 51 installed single-party fault families across Direction A, Direction B, and block faults",
        label: "51-family matrix part 3",
        timeoutMs: 1_200_000,
        scenarios: part3,
      },
    ];
  },
);
