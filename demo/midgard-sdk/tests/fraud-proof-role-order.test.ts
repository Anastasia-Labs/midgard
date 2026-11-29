import { deploymentFamilyStepNames } from "@al-ft/midgard-core/deployment-manifest-identity";
import { describe, expect, it } from "vitest";

import {
  checkDistinctAssetAccumulationLimitRoleOrder,
  DISTINCT_ASSET_ACCUMULATION_LIMIT_ROLE_ORDER,
} from "../src/fraud-proof/contracts/families/distinct-asset-accumulation-limit.js";
import {
  checkExecutionNativeScriptInvalidRoleOrder,
  EXECUTION_NATIVE_SCRIPT_INVALID_ROLE_ORDER,
} from "../src/fraud-proof/contracts/families/execution-native-script-invalid.js";
import {
  checkExecutionSourceScriptDecodingRoleOrder,
  EXECUTION_SOURCE_SCRIPT_DECODING_ROLE_ORDER,
} from "../src/fraud-proof/contracts/families/execution-source-script-decoding.js";
import {
  checkMissingRedeemerRoleOrder,
  MISSING_REDEEMER_ROLE_ORDER,
} from "../src/fraud-proof/contracts/families/missing-redeemer.js";
import {
  checkMissingScriptSourceRoleOrder,
  MISSING_SCRIPT_SOURCE_ROLE_ORDER,
} from "../src/fraud-proof/contracts/families/missing-script-source.js";
import {
  checkReceivePurposeLanguageRoleOrder,
  RECEIVE_PURPOSE_LANGUAGE_ROLE_ORDER,
} from "../src/fraud-proof/contracts/families/receive-purpose-language.js";
import {
  checkScriptIntegrityHashMismatchRoleOrder,
  SCRIPT_INTEGRITY_HASH_MISMATCH_ROLE_ORDER,
} from "../src/fraud-proof/contracts/families/script-integrity-hash-mismatch.js";
import {
  checkUnusedRedeemerRoleOrder,
  UNUSED_REDEEMER_ROLE_ORDER,
} from "../src/fraud-proof/contracts/families/unused-redeemer.js";
import {
  checkUnusedScriptWitnessRoleOrder,
  UNUSED_SCRIPT_WITNESS_ROLE_ORDER,
} from "../src/fraud-proof/contracts/families/unused-script-witness.js";

type Family = {
  readonly label: string;
  readonly family: Parameters<typeof deploymentFamilyStepNames>[0];
  readonly check: typeof checkMissingRedeemerRoleOrder;
  readonly order: readonly string[];
};

const families: readonly Family[] = [
  {
    label: "distinct-asset-accumulation-limit",
    family: "distinctAssetAccumulationLimit",
    check: checkDistinctAssetAccumulationLimitRoleOrder,
    order: DISTINCT_ASSET_ACCUMULATION_LIMIT_ROLE_ORDER,
  },
  {
    label: "execution-native-script-invalid",
    family: "executionNativeScriptInvalid",
    check: checkExecutionNativeScriptInvalidRoleOrder,
    order: EXECUTION_NATIVE_SCRIPT_INVALID_ROLE_ORDER,
  },
  {
    label: "execution-source-script-decoding",
    family: "executionSourceScriptDecoding",
    check: checkExecutionSourceScriptDecodingRoleOrder,
    order: EXECUTION_SOURCE_SCRIPT_DECODING_ROLE_ORDER,
  },
  {
    label: "missing-redeemer",
    family: "missingRedeemer",
    check: checkMissingRedeemerRoleOrder,
    order: MISSING_REDEEMER_ROLE_ORDER,
  },
  {
    label: "missing-script-source",
    family: "missingScriptSource",
    check: checkMissingScriptSourceRoleOrder,
    order: MISSING_SCRIPT_SOURCE_ROLE_ORDER,
  },
  {
    label: "receive-purpose-language",
    family: "receivePurposeLanguage",
    check: checkReceivePurposeLanguageRoleOrder,
    order: RECEIVE_PURPOSE_LANGUAGE_ROLE_ORDER,
  },
  {
    label: "script-integrity-hash-mismatch",
    family: "scriptIntegrityHashMismatch",
    check: checkScriptIntegrityHashMismatchRoleOrder,
    order: SCRIPT_INTEGRITY_HASH_MISMATCH_ROLE_ORDER,
  },
  {
    label: "unused-redeemer",
    family: "unusedRedeemer",
    check: checkUnusedRedeemerRoleOrder,
    order: UNUSED_REDEEMER_ROLE_ORDER,
  },
  {
    label: "unused-script-witness",
    family: "unusedScriptWitness",
    check: checkUnusedScriptWitnessRoleOrder,
    order: UNUSED_SCRIPT_WITNESS_ROLE_ORDER,
  },
];

describe.each(families)(
  "$label role order",
  ({ label, family, check, order }) => {
    const manifestSteps = () => [...deploymentFamilyStepNames(family)];

    it("names every manifest step in the manifest's order", () => {
      expect(manifestSteps()).toHaveLength(order.length);
      expect(() => check(manifestSteps())).not.toThrow();
    });

    it("refuses a manifest that swaps its first two steps", () => {
      const [first, second, ...rest] = manifestSteps();
      expect(() => check([second!, first!, ...rest])).toThrow(
        `${label} role ${order[0]} is ${first}, but manifest step 0 is ${second}`,
      );
    });

    it("refuses a manifest with a step more or less than the roles", () => {
      const steps = manifestSteps();
      for (const changed of [steps.slice(1), [...steps, steps[0]!]])
        expect(() => check(changed)).toThrow(
          `${label} has ${order.length} roles; the manifest has ${changed.length} steps`,
        );
    });
  },
);
