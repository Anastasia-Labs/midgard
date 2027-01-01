import {
  checkFamilyRoleOrder,
  deploymentFamilyStepNames,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import { describe, expect, it } from "vitest";

import { DISTINCT_ASSET_ACCUMULATION_LIMIT_ROLE_MEMBERS } from "../src/fraud-proof/contracts/families/distinct-asset-accumulation-limit.js";
import { EXECUTION_NATIVE_SCRIPT_INVALID_ROLE_MEMBERS } from "../src/fraud-proof/contracts/families/execution-native-script-invalid.js";
import { EXECUTION_SOURCE_SCRIPT_DECODING_ROLE_MEMBERS } from "../src/fraud-proof/contracts/families/execution-source-script-decoding.js";
import { MISSING_REDEEMER_ROLE_MEMBERS } from "../src/fraud-proof/contracts/families/missing-redeemer.js";
import { MISSING_SCRIPT_SOURCE_ROLE_MEMBERS } from "../src/fraud-proof/contracts/families/missing-script-source.js";
import { RECEIVE_PURPOSE_LANGUAGE_ROLE_MEMBERS } from "../src/fraud-proof/contracts/families/receive-purpose-language.js";
import { SCRIPT_INTEGRITY_HASH_MISMATCH_ROLE_MEMBERS } from "../src/fraud-proof/contracts/families/script-integrity-hash-mismatch.js";
import { UNUSED_REDEEMER_ROLE_MEMBERS } from "../src/fraud-proof/contracts/families/unused-redeemer.js";
import { UNUSED_SCRIPT_WITNESS_ROLE_MEMBERS } from "../src/fraud-proof/contracts/families/unused-script-witness.js";

type Family = {
  readonly label: string;
  readonly family: Parameters<typeof deploymentFamilyStepNames>[0];
  readonly members: Parameters<typeof checkFamilyRoleOrder>[1];
};

const families: readonly Family[] = [
  {
    label: "distinct-asset-accumulation-limit",
    family: "distinctAssetAccumulationLimit",
    members: DISTINCT_ASSET_ACCUMULATION_LIMIT_ROLE_MEMBERS,
  },
  {
    label: "execution-native-script-invalid",
    family: "executionNativeScriptInvalid",
    members: EXECUTION_NATIVE_SCRIPT_INVALID_ROLE_MEMBERS,
  },
  {
    label: "execution-source-script-decoding",
    family: "executionSourceScriptDecoding",
    members: EXECUTION_SOURCE_SCRIPT_DECODING_ROLE_MEMBERS,
  },
  {
    label: "missing-redeemer",
    family: "missingRedeemer",
    members: MISSING_REDEEMER_ROLE_MEMBERS,
  },
  {
    label: "missing-script-source",
    family: "missingScriptSource",
    members: MISSING_SCRIPT_SOURCE_ROLE_MEMBERS,
  },
  {
    label: "receive-purpose-language",
    family: "receivePurposeLanguage",
    members: RECEIVE_PURPOSE_LANGUAGE_ROLE_MEMBERS,
  },
  {
    label: "script-integrity-hash-mismatch",
    family: "scriptIntegrityHashMismatch",
    members: SCRIPT_INTEGRITY_HASH_MISMATCH_ROLE_MEMBERS,
  },
  {
    label: "unused-redeemer",
    family: "unusedRedeemer",
    members: UNUSED_REDEEMER_ROLE_MEMBERS,
  },
  {
    label: "unused-script-witness",
    family: "unusedScriptWitness",
    members: UNUSED_SCRIPT_WITNESS_ROLE_MEMBERS,
  },
];

const manifestSteps = (family: Family["family"]) => [
  ...deploymentFamilyStepNames(family),
];

describe.each(families)("$label role order", ({ label, family, members }) => {
  it("names every manifest step in the manifest's order", () => {
    expect(() =>
      checkFamilyRoleOrder(label, members, manifestSteps(family)),
    ).not.toThrow();
  });
});

describe("checkFamilyRoleOrder", () => {
  const { label, family, members } = families[0]!;
  const check = (steps: Parameters<typeof checkFamilyRoleOrder>[2]) =>
    checkFamilyRoleOrder(label, members, steps);

  it("refuses a manifest that swaps its first two steps", () => {
    const [first, second, ...rest] = manifestSteps(family);
    expect(() => check([second!, first!, ...rest])).toThrow(
      `${label} role ${members[0]![0]} is ${first}, but manifest step 0 is ${second}`,
    );
  });

  it("refuses a manifest with a step more or less than the roles", () => {
    const steps = manifestSteps(family);
    for (const changed of [steps.slice(1), [...steps, steps[0]!]])
      expect(() => check(changed)).toThrow(
        `${label} has ${members.length} roles; the manifest has ${changed.length} steps`,
      );
  });
});
