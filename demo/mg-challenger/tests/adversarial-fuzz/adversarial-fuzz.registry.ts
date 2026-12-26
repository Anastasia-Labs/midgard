import { WATCHER_INSTALLED_WORKFLOW_CATEGORIES } from "../../src/fault-proofs/fault-proof-application.production-dependencies.js";
import { makeExtendedRng } from "./adversarial-fuzz.config.js";
import { generateOneDifferentialScenario } from "./adversarial-fuzz.differential.js";
import { generateOneDirBAttackScenario } from "./adversarial-fuzz.dir-b-all.js";
import {
  generateRandomizedMultiBlockScenario,
  generateRandomizedRestartScenario,
} from "./adversarial-fuzz.multiblock.js";
import {
  buildBlockLevelScenarios,
  buildCompoundScenarios,
  buildHonestRandomScenario,
} from "./adversarial-fuzz.mutations-block.js";
import {
  buildEarlyPhaseScenarios,
  EARLY_PHASE_FAMILIES,
} from "./adversarial-fuzz.mutations-early.js";
import {
  buildLatePhaseScenarios,
  LATE_PHASE_FAMILIES,
} from "./adversarial-fuzz.mutations-late.js";
import { generateRandomizedScaleScenario } from "./adversarial-fuzz.scale.js";
import type {
  AdversarialScenario,
  SinglePartyFaultCategory,
} from "./adversarial-fuzz.types.js";

/** All 51 single-party fault categories installed in mg-challenger. */
export const ALL_SINGLE_PARTY_CATEGORIES: readonly SinglePartyFaultCategory[] =
  Object.freeze(
    WATCHER_INSTALLED_WORKFLOW_CATEGORIES.filter(
      (category): category is SinglePartyFaultCategory =>
        category !== "validationTraceDispute",
    ),
  );

/** Family-level filter tags recognized by `MIDGARD_ADVERSARIAL_FUZZ_FAMILIES`. */
export const KNOWN_ADVERSARIAL_FAMILY_TAGS: ReadonlySet<string> = new Set([
  ...ALL_SINGLE_PARTY_CATEGORIES,
  "honest",
  "compound",
  "differential",
  "scale",
  "dir_b_all",
  "multi_block",
  "restart",
]);

const BLOCK_LEVEL_FAMILIES: readonly SinglePartyFaultCategory[] = Object.freeze(
  [
    "doubleSpend",
    "l2TxMistag",
    "doubleWithdraw",
    "withdrawalMistag",
    "withdrawnInput",
    "withdrawnReferenceInput",
    "fabricatedDeposit",
    "fabricatedWithdrawal",
    "transitionTrace",
    "daHashPreimage",
  ],
);

/**
 * Seeds that previously uncovered a real prover, classifier, or validator
 * defect are pinned here permanently so they execute on every CI run.
 */
export const PINNED_REGRESSION_SEEDS: readonly Readonly<{
  readonly seed: number;
  readonly family: SinglePartyFaultCategory;
  readonly direction: "A" | "B" | "block";
  readonly reason: string;
}>[] = Object.freeze([
  {
    seed: 332_987_389,
    family: "doubleSpend",
    direction: "block",
    reason: "doubleSpend workflow crashed on mempool-pending L1 observation",
  },
  {
    seed: 542_139_492,
    family: "transitionTrace",
    direction: "block",
    reason:
      "transitionTrace step_06 omitted field-0/field-2 carriage prerequisites",
  },
  {
    seed: 3_167_213_258,
    family: "networkId",
    direction: "B",
    reason:
      "networkId Dir B omitted forcedScan in adapterConfig and hardcoded scriptExecution on publish-field",
  },
  {
    seed: 606_466_438,
    family: "minFee",
    direction: "B",
    reason:
      "stacked withFieldCarriagePrerequisite wrappers caused infinite loop on multi-field minFee Dir B",
  },
]);

/** Verify that every installed single-party category is registered and built. */
const assertCompleteSinglePartyCoverage = (
  scenarios: readonly AdversarialScenario[],
): void => {
  const registeredFamilies = new Set<string>([
    ...BLOCK_LEVEL_FAMILIES,
    ...EARLY_PHASE_FAMILIES,
    ...LATE_PHASE_FAMILIES,
  ]);
  const missingFromRegistry = ALL_SINGLE_PARTY_CATEGORIES.filter(
    (category) => !registeredFamilies.has(category),
  );
  if (missingFromRegistry.length > 0) {
    throw new Error(
      `Adversarial fuzz registry omits installed single-party families: ${missingFromRegistry.join(", ")}`,
    );
  }
  const coveredInMatrix = new Set<string>(
    scenarios.map((scenario) => scenario.family),
  );
  const missingFromMatrix = ALL_SINGLE_PARTY_CATEGORIES.filter(
    (category) => !coveredInMatrix.has(category),
  );
  if (missingFromMatrix.length > 0) {
    throw new Error(
      `Adversarial fuzz matrix omits installed single-party families: ${missingFromMatrix.join(", ")}`,
    );
  }
};

/**
 * Build the complete deterministic matrix covering all 51 single-party families
 * (Dir A, block faults, and the 2 Dir-B-only families; full 51-case Dir-B coverage
 * lives authoritatively in `dir-b-all`).
 */
export const buildFullSinglePartyMatrix = (
  baseSeed: number,
  familyFilter: ReadonlySet<string> | null = null,
): readonly AdversarialScenario[] => {
  const rng = makeExtendedRng(baseSeed);
  const all: AdversarialScenario[] = [
    ...buildBlockLevelScenarios(rng.int(0x7fff_ffff)),
    ...buildEarlyPhaseScenarios(rng.int(0x7fff_ffff)),
    ...buildLatePhaseScenarios(rng.int(0x7fff_ffff)),
  ];
  assertCompleteSinglePartyCoverage(all);
  if (familyFilter === null) return Object.freeze(all);
  return Object.freeze(
    all.filter(
      (scenario) =>
        familyFilter.has(scenario.family) || familyFilter.has(scenario.id),
    ),
  );
};

/**
 * Generate one randomized cross-stack scenario from a seed, sampling across
 * every adversarial generator:
 * - honest randomized blocks (~10%, asserting 0 false positives)
 * - unconstrained combinatorial differential oracle mutator (~30%)
 * - all-vs-all 49-variant Direction B attacks (~20%)
 * - adversarial-scale Tier-2/Tier-3/multi-chunk/high-fanout (~15%)
 * - multi-block chains (~5%) & mid-proof crash/restart (~5%)
 * - compound / single-family Dir A / block-level pool (~15%)
 */
export const generateRandomizedScenario = (
  seed: number,
  index: number,
  familyFilter: ReadonlySet<string> | null = null,
): AdversarialScenario => {
  const rng = makeExtendedRng(seed);
  if (familyFilter !== null) {
    if (familyFilter.has("honest")) return buildHonestRandomScenario(seed);
    if (familyFilter.has("differential")) {
      return generateOneDifferentialScenario(seed, index);
    }
    if (familyFilter.has("scale")) {
      return generateRandomizedScaleScenario(seed, index);
    }
    if (familyFilter.has("dir_b_all")) {
      return generateOneDirBAttackScenario(seed, index);
    }
    if (familyFilter.has("multi_block")) {
      return generateRandomizedMultiBlockScenario(seed, index);
    }
    if (familyFilter.has("restart")) {
      return generateRandomizedRestartScenario(seed, index);
    }
    if (familyFilter.has("compound")) {
      const compounds = buildCompoundScenarios(seed);
      return rng.pick(compounds);
    }
    const matching = buildFullSinglePartyMatrix(seed, familyFilter);
    if (matching.length === 0) {
      throw new Error(
        `MIDGARD_ADVERSARIAL_FUZZ_FAMILIES matched no scenarios: ${[...familyFilter].join(",")}`,
      );
    }
    return rng.pick(matching);
  }
  const bucket = rng.int(20);
  if (bucket < 2) {
    const scenario = buildHonestRandomScenario(seed);
    return { ...scenario, id: `fuzz-${index.toString()}-${scenario.id}` };
  }
  if (bucket < 8) {
    return generateOneDifferentialScenario(seed, index);
  }
  if (bucket < 12) {
    return generateOneDirBAttackScenario(seed, index);
  }
  if (bucket < 15) {
    return generateRandomizedScaleScenario(seed, index);
  }
  if (bucket === 15) {
    return generateRandomizedMultiBlockScenario(seed, index);
  }
  if (bucket === 16) {
    return generateRandomizedRestartScenario(seed, index);
  }
  if (bucket < 18) {
    const compounds = buildCompoundScenarios(seed);
    const chosen = rng.pick(compounds);
    return { ...chosen, id: `fuzz-${index.toString()}-${chosen.id}` };
  }
  const pool = buildFullSinglePartyMatrix(seed, null);
  const chosen = rng.pick(pool);
  return { ...chosen, id: `fuzz-${index.toString()}-${chosen.id}` };
};
