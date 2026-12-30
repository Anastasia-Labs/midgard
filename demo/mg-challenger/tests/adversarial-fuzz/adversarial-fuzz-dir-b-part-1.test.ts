import {
  assertAll49RejectionReasonArmsCovered,
  buildAdversarialDirBAttackScenarios,
  buildAll49DirBMatrixScenarios,
} from "./adversarial-fuzz.dir-b-all.js";
import {
  filterAdversarialScenarios,
  registerAdversarialFuzzSuite,
} from "./adversarial-fuzz.suite-runner.js";

registerAdversarialFuzzSuite(
  "cross-stack adversarial fuzzing: Direction B all-vs-all part 1 (mg-challenger -> Plutarch V3 -> PV11 Emulator)",
  (config) => {
    const allDirB = buildAll49DirBMatrixScenarios(config.seed ^ 0x6666_7777);
    const attacks = buildAdversarialDirBAttackScenarios(
      config.seed ^ 0x7777_8888,
      16,
    );
    const combined = [...allDirB, ...attacks];
    return [
      {
        name: "covers all 49 RejectionReason variants, both multi-owner Dir-B routes, and all-vs-all Direction B attacks (part 1)",
        label: "dir-b all-vs-all part 1",
        timeoutMs: 1_200_000,
        scenarios: filterAdversarialScenarios(
          config.familyFilter,
          combined.filter((_, index) => index % 3 === 0),
        ),
        beforeRun: assertAll49RejectionReasonArmsCovered,
      },
    ];
  },
);
