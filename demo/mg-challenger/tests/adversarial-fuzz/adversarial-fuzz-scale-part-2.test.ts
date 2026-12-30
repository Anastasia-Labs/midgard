import { buildAdversarialScaleScenarios } from "./adversarial-fuzz.scale.js";
import {
  filterAdversarialScenarios,
  registerAdversarialFuzzSuite,
} from "./adversarial-fuzz.suite-runner.js";

// Complement of `isScalePart1Index` in `adversarial-fuzz-scale-part-1.test.ts`.
const isScalePart2Index = (index: number): boolean =>
  index === 20 || (index !== 19 && index % 2 === 1);

registerAdversarialFuzzSuite(
  "cross-stack adversarial fuzzing: adversarial scale part 2 (mg-challenger -> Plutarch V3 -> PV11 Emulator)",
  (config) => {
    const allScale = buildAdversarialScaleScenarios(config.seed ^ 0x4444_5555);
    return [
      {
        name: "proves adversarial-scale blocks part 2 (balanced Tier-2/Tier-3, 100-asset, 30-witness, 140-node script, deep MPF cases)",
        label: "adversarial scale part 2",
        timeoutMs: 1_200_000,
        scenarios: filterAdversarialScenarios(
          config.familyFilter,
          allScale.filter((_, index) => isScalePart2Index(index)),
        ),
      },
    ];
  },
);
