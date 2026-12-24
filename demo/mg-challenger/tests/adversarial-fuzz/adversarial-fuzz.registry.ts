import { WATCHER_INSTALLED_WORKFLOW_CATEGORIES } from "../../src/fault-proofs/fault-proof-application.production-dependencies.js";
import { makeExtendedRng } from "./adversarial-fuzz.config.js";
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

export const BLOCK_LEVEL_FAMILIES: readonly SinglePartyFaultCategory[] =
  Object.freeze([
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
  ]);

/**
 * Seeds that previously uncovered a real prover, classifier, or validator
 * defect are pinned here permanently so they execute on every CI run.
 */
export const PINNED_REGRESSION_SEEDS: readonly Readonly<{
  readonly seed: number;
  readonly family: SinglePartyFaultCategory;
  readonly reason: string;
}>[] = Object.freeze([
  {
    seed: 332_987_389,
    family: "doubleSpend",
    reason: "doubleSpend workflow crashed on mempool-pending L1 observation",
  },
  {
    seed: 542_139_492,
    family: "transitionTrace",
    reason:
      "transitionTrace step_06 omitted field-0/field-2 carriage prerequisites",
  },
  {
    seed: 3_167_213_258,
    family: "networkId",
    reason:
      "networkId Dir B omitted forcedScan in adapterConfig and hardcoded scriptExecution on publish-field",
  },
  {
    seed: 606_466_438,
    family: "minFee",
    reason:
      "stacked withFieldCarriagePrerequisite wrappers caused infinite loop on multi-field minFee Dir B",
  },
]);

/** Verify at module load that every installed single-party category is registered. */
export const assertCompleteSinglePartyCoverage = (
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

/** Build the complete deterministic matrix covering all 51 single-party families (Dir A & Dir B). */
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
 * Generate one randomized cross-stack scenario from a seed, sampling across:
 * - honest randomized blocks (~15%, asserting 0 false positives)
 * - compound multi-fault Dir A / Dir B masking / out-of-domain Dir B (~30%)
 * - randomized single-family Dir A / Dir B / block-level cases (~55%)
 */
export const generateRandomizedScenario = (
  seed: number,
  index: number,
  familyFilter: ReadonlySet<string> | null = null,
): AdversarialScenario => {
  const rng = makeExtendedRng(seed);
  if (familyFilter !== null) {
    if (familyFilter.has("honest")) return buildHonestRandomScenario(seed);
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
  if (bucket < 3) {
    const scenario = buildHonestRandomScenario(seed);
    return { ...scenario, id: `fuzz-${index.toString()}-${scenario.id}` };
  }
  if (bucket < 9) {
    const compounds = buildCompoundScenarios(seed);
    const chosen = rng.pick(compounds);
    return { ...chosen, id: `fuzz-${index.toString()}-${chosen.id}` };
  }
  const pool = buildFullSinglePartyMatrix(seed, null);
  const chosen = rng.pick(pool);
  return { ...chosen, id: `fuzz-${index.toString()}-${chosen.id}` };
};
