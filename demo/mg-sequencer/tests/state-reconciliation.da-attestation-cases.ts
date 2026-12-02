import type * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import { evaluateStateReconciliation } from "../src/commands/state-reconciliation.check-ledger-cache.js";
import type { StateReconciliationInput } from "../src/commands/state-reconciliation.walk-merged-chain.js";
import { input, NOW, TIP } from "./state-reconciliation.consistent-sql.js";

export const registerDaAttestationReconciliationCases = () => {
  describe("da-attestation", () => {
    const tipWith = (
      daStatus: SDK.DaAvailabilityChallengeStatusKind | null,
      nowMs: number,
      allowInFlight = false,
    ): StateReconciliationInput => ({
      ...input(
        ({ l1 }) => ({
          l1: {
            ...l1,
            unmerged: l1.unmerged.map((h) => ({ ...h, daStatus })),
          },
        }),
        allowInFlight,
      ),
      nowMs,
    });
    const daCheck = (report: ReturnType<typeof evaluateStateReconciliation>) =>
      report.checks.find((c) => c.id === "da-attestation")!;

    it("passes unchallenged and published pre-commit DA headers cleanly", () => {
      for (const daStatus of [null, "Published"] as const) {
        const check = daCheck(
          evaluateStateReconciliation(tipWith(daStatus, NOW)),
        );
        expect(check.status).toBe("PASS");
        expect(check.notes).toEqual([]);
      }
    });

    it("notes open availability challenges on unmerged headers", () => {
      const check = daCheck(
        evaluateStateReconciliation(tipWith("Challenged", NOW)),
      );
      expect(check.status).toBe("WARN");
      expect(check.notes.join("\n")).toContain(`header ${TIP}`);
    });
  });
};
