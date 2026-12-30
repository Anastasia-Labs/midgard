import { buildAdversarialScaleScenarios } from "./adversarial-fuzz.scale.js";
import {
  filterAdversarialScenarios,
  registerAdversarialFuzzSuite,
} from "./adversarial-fuzz.suite-runner.js";

// Split the two heavy 140-node-ns Dir-B cases (indices 18 and 20) across part 1
// and part 2 so both shards carry equal proofTx load.
const isScalePart1Index = (index: number): boolean =>
  index === 19 || (index !== 20 && index % 2 === 0);

registerAdversarialFuzzSuite(
  "cross-stack adversarial fuzzing: adversarial scale part 1 (mg-challenger -> Plutarch V3 -> PV11 Emulator)",
  (config) => {
    const allScale = buildAdversarialScaleScenarios(config.seed ^ 0x4444_5555);
    return [
      {
        name: "proves adversarial-scale blocks part 1 (balanced Tier-2/Tier-3, 100-asset, 30-witness, 140-node script cases)",
        label: "adversarial scale part 1",
        timeoutMs: 1_200_000,
        scenarios: filterAdversarialScenarios(
          config.familyFilter,
          allScale.filter((_, index) => isScalePart1Index(index)),
        ),
      },
    ];
  },
);
