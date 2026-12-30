import {
  buildRandomizedCorpusScenarios,
  registerAdversarialFuzzSuite,
} from "./adversarial-fuzz.suite-runner.js";

registerAdversarialFuzzSuite(
  "cross-stack adversarial fuzzing: pinned & randomized corpus (mg-challenger -> Plutarch V3 -> PV11 Emulator)",
  (config) => [
    {
      name: "proves seeded randomized adversarial fuzz corpus and pinned regressions",
      label: "pinned & randomized corpus",
      timeoutMs:
        config.soakSeconds > 0 ? (config.soakSeconds + 600) * 1_000 : 1_800_000,
      scenarios: buildRandomizedCorpusScenarios(config),
      enableSoak: true,
    },
  ],
);
