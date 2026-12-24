import {
  buildEarlyPhaseP012Scenarios,
  EARLY_P012_FAMILIES,
} from "./adversarial-fuzz.mutations-early-p012.js";
import {
  buildEarlyPhaseP345Scenarios,
  EARLY_P345_FAMILIES,
} from "./adversarial-fuzz.mutations-early-p345.js";
import type {
  AdversarialScenario,
  SinglePartyFaultCategory,
} from "./adversarial-fuzz.types.js";

export const EARLY_PHASE_FAMILIES: readonly SinglePartyFaultCategory[] =
  Object.freeze([...EARLY_P012_FAMILIES, ...EARLY_P345_FAMILIES]);

export const buildEarlyPhaseScenarios = (
  baseSeed: number,
): readonly AdversarialScenario[] => [
  ...buildEarlyPhaseP012Scenarios(baseSeed),
  ...buildEarlyPhaseP345Scenarios(baseSeed),
];
