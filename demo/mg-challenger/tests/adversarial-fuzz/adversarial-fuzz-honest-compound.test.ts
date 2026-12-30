import { makeExtendedRng } from "./adversarial-fuzz.config.js";
import {
  buildCompoundScenarios,
  buildHonestRandomScenario,
} from "./adversarial-fuzz.mutations-block.js";
import {
  filterAdversarialScenarios,
  registerAdversarialFuzzSuite,
} from "./adversarial-fuzz.suite-runner.js";

registerAdversarialFuzzSuite(
  "cross-stack adversarial fuzzing: honest & compound (mg-challenger -> Plutarch V3 -> PV11 Emulator)",
  (config) => {
    const rng = makeExtendedRng(config.seed ^ 0x1111_2222);
    const honest = filterAdversarialScenarios(
      config.familyFilter,
      Array.from({ length: 3 }, () =>
        buildHonestRandomScenario(rng.int(0x7fff_ffff)),
      ),
    );
    const compounds = filterAdversarialScenarios(
      config.familyFilter,
      buildCompoundScenarios(config.seed ^ 0x3333_4444),
    );
    return [
      {
        name: "classifies randomized honest blocks as healthy with zero false positives",
        label: "honest",
        timeoutMs: 300_000,
        scenarios: honest,
      },
      {
        name: "proves compound multi-fault Direction A blocks",
        label: "compound",
        timeoutMs: 600_000,
        scenarios: compounds,
      },
    ];
  },
);
