// Midgard's local ESLint plugin: repository rules that can be checked from the
// syntax tree, reported through a shrink-only baseline (baseline.mjs);
// `max-code-lines` alone has no baseline.
//
// Every rule has fixtures under fixtures/ with `// ruleid:` and `// ok:`
// cases, and ../eslint-plugin-midgard.test.mjs fails a rule without them.
// Each rule file's header says what the rule cannot see;
// docs/agents/lint-rules.md says how to change the baseline.

import applyParamsThroughBlueprint from "./rules/apply-params-through-blueprint.mjs";
import depthThroughHeads from "./rules/depth-through-heads.mjs";
import exactFeeNoChangeOutput from "./rules/exact-fee-no-change-output.mjs";
import faultProofReferenceScriptsOnly from "./rules/fault-proof-reference-scripts-only.mjs";
import localUplcEval from "./rules/local-uplc-eval.mjs";
import localeCompareExplicitLocale from "./rules/locale-compare-explicit-locale.mjs";
import maxCodeLines from "./rules/max-code-lines.mjs";
import noCrossPackageRoot from "./rules/no-cross-package-root.mjs";
import noOwnPackageBarrel from "./rules/no-own-package-barrel.mjs";
import noRecursivePlutusData from "./rules/no-recursive-plutus-data.mjs";
import nodeCliOperatorCommandsOnly from "./rules/node-cli-operator-commands-only.mjs";
import redeemerIndexFromBuilder from "./rules/redeemer-index-from-builder.mjs";
import scopedUtxoOverride from "./rules/scoped-utxo-override.mjs";
import testsObserveBehavior from "./rules/tests-observe-behavior.mjs";
import validFromWallClockMargin from "./rules/valid-from-wall-clock-margin.mjs";

export { loadBaseline } from "./baseline.mjs";

export const PLUGIN_NAME = "midgard";

export default {
  meta: { name: "eslint-plugin-midgard" },
  rules: {
    "apply-params-through-blueprint": applyParamsThroughBlueprint,
    "depth-through-heads": depthThroughHeads,
    "exact-fee-no-change-output": exactFeeNoChangeOutput,
    "fault-proof-reference-scripts-only": faultProofReferenceScriptsOnly,
    "local-uplc-eval": localUplcEval,
    "locale-compare-explicit-locale": localeCompareExplicitLocale,
    "max-code-lines": maxCodeLines,
    "no-cross-package-root": noCrossPackageRoot,
    "no-own-package-barrel": noOwnPackageBarrel,
    "no-recursive-plutus-data": noRecursivePlutusData,
    "node-cli-operator-commands-only": nodeCliOperatorCommandsOnly,
    "redeemer-index-from-builder": redeemerIndexFromBuilder,
    "scoped-utxo-override": scopedUtxoOverride,
    "tests-observe-behavior": testsObserveBehavior,
    "valid-from-wall-clock-margin": validFromWallClockMargin,
  },
};
