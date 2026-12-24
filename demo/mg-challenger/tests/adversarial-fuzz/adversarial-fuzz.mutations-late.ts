import {
  buildLatePhaseP67Scenarios,
  LATE_P67_FAMILIES,
} from "./adversarial-fuzz.mutations-late-p67.js";
import {
  buildLatePhaseP89Scenarios,
  LATE_P89_FAMILIES,
} from "./adversarial-fuzz.mutations-late-p89.js";
import type {
  AdversarialScenario,
  SinglePartyFaultCategory,
} from "./adversarial-fuzz.types.js";

export const LATE_PHASE_FAMILIES: readonly SinglePartyFaultCategory[] =
  Object.freeze([...LATE_P67_FAMILIES, ...LATE_P89_FAMILIES]);

export const buildLatePhaseScenarios = (
  baseSeed: number,
): readonly AdversarialScenario[] => [
  ...buildLatePhaseP67Scenarios(baseSeed),
  ...buildLatePhaseP89Scenarios(baseSeed),
];
