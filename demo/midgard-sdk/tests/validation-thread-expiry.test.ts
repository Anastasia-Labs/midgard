import { MIDGARD_VALIDATION_DISPUTE_MAX_DURATION_MS } from "@al-ft/midgard-core/validation-dispute";
import { describe, expect, it } from "vitest";

import {
  buildValidationThreadExpiry,
  CEK_CORE_STAGE_TITLES,
  getBlueprintValidator,
  VALIDATION_TRACE_DISPUTE_FAULT_PROOF_TITLES,
} from "../src/index.js";
import { applyExpectedScriptParams } from "./fault-proof.expected-parameter-application.js";
import {
  compiledScript,
  loadBlueprint,
} from "./fault-proof.publication-tx-overhead-bytes.js";

const threadPolicyId = "5a".repeat(28);

describe("validation-case thread expiry", () => {
  it("is built only with the case duration the case validator applies", () => {
    const blueprint = loadBlueprint();

    for (const caseDurationMs of [
      MIDGARD_VALIDATION_DISPUTE_MAX_DURATION_MS - 1,
      MIDGARD_VALIDATION_DISPUTE_MAX_DURATION_MS + 1,
      0,
    ]) {
      expect(() =>
        buildValidationThreadExpiry(blueprint, threadPolicyId, caseDurationMs),
      ).toThrow(/differs from the case's D_case/);
    }

    const expiry = buildValidationThreadExpiry(
      blueprint,
      threadPolicyId,
      MIDGARD_VALIDATION_DISPUTE_MAX_DURATION_MS,
    );
    expect(expiry.withdrawalScriptCBOR).toBe(
      applyExpectedScriptParams(
        compiledScript(
          blueprint,
          VALIDATION_TRACE_DISPUTE_FAULT_PROOF_TITLES.threadExpiry,
        ),
        [threadPolicyId, BigInt(MIDGARD_VALIDATION_DISPUTE_MAX_DURATION_MS)],
      ),
    );
  });

  it("declares thread_expiry_script_hash last only on the 4 direct-expiry holders", () => {
    const blueprint = loadBlueprint();
    for (const title of [
      VALIDATION_TRACE_DISPUTE_FAULT_PROOF_TITLES.award,
      VALIDATION_TRACE_DISPUTE_FAULT_PROOF_TITLES.boundary,
      VALIDATION_TRACE_DISPUTE_FAULT_PROOF_TITLES.game,
      VALIDATION_TRACE_DISPUTE_FAULT_PROOF_TITLES.timeout,
    ]) {
      const params =
        getBlueprintValidator(blueprint, title).parameters?.map(
          (p) => p.title,
        ) ?? [];
      expect(params.at(-1), title).toBe("thread_expiry_script_hash");
    }
    for (const title of [
      VALIDATION_TRACE_DISPUTE_FAULT_PROOF_TITLES.disputeBond,
      CEK_CORE_STAGE_TITLES.settle,
      CEK_CORE_STAGE_TITLES.semanticFailureRoots,
    ]) {
      const params =
        getBlueprintValidator(blueprint, title).parameters?.map(
          (p) => p.title,
        ) ?? [];
      expect(params, title).not.toContain("thread_expiry_script_hash");
    }
  });
});
