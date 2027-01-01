import { describe, expect, it } from "vitest";

import { FAMILY_APPLICATION_REGISTRY } from "../src/workflow/family-application-registry.family-application-registry.js";
import {
  launchScopeRequires,
  PREDECESSOR_LEDGER_PROOF_CATEGORIES,
} from "../src/workflow/replay-requirements.js";

/**
 * The replay requirement set the header classifier reads, checked against the
 * registry's host-infrastructure flags.
 */
describe("replay requirement sets", () => {
  it("requires the admitted replay context for every predecessor-ledger family", () => {
    // Each of these families reads the classifier-admitted predecessor from
    // the replay context; the registry's replay-context set is wider because
    // other families re-derive their artifact from the same context without
    // opening the previous ledger.
    expect([...PREDECESSOR_LEDGER_PROOF_CATEGORIES].sort()).toEqual([
      "noReferenceInput",
      "nonExistentInput",
      "resolvedOutputNonCanonical",
      "spendInputSignerMissing",
      "transitionTrace",
    ]);
    const replayContextFamilies = Object.values(FAMILY_APPLICATION_REGISTRY)
      .filter((record) => record.requires.includes("replayContext"))
      .map((record) => record.category);
    for (const category of PREDECESSOR_LEDGER_PROOF_CATEGORIES)
      expect(replayContextFamilies).toContain(category);
    expect(replayContextFamilies.length).toBeGreaterThan(
      PREDECESSOR_LEDGER_PROOF_CATEGORIES.length,
    );
  });

  it("answers a launch scope by membership", () => {
    expect(
      launchScopeRequires(
        ["zeroInput", "transitionTrace"],
        PREDECESSOR_LEDGER_PROOF_CATEGORIES,
      ),
    ).toBe(true);
    expect(
      launchScopeRequires(
        ["zeroInput", "minAda"],
        PREDECESSOR_LEDGER_PROOF_CATEGORIES,
      ),
    ).toBe(false);
    expect(launchScopeRequires([], PREDECESSOR_LEDGER_PROOF_CATEGORIES)).toBe(
      false,
    );
  });
});
