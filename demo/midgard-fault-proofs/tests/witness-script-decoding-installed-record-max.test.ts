/** The maximum undecodable reference script (kind 1) recorded and convicted
 * through the installed watcher application. */
import { describe, expect, it, vi } from "vitest";

const hooks = vi.hoisted(() => ({
  binding: undefined as unknown,
  authority: undefined as unknown,
}));
vi.mock("../src/workflow/deployment-manifest-binding.js", async (load) => ({
  ...(await load<
    typeof import("../src/workflow/deployment-manifest-binding.js")
  >()),
  bindFraudProofWorkflowDeployment: async () => hooks.binding,
}));
vi.mock("../src/workflow/family-l1-observation.js", async (load) => {
  const actual =
    await load<typeof import("../src/workflow/family-l1-observation.js")>();
  return {
    ...actual,
    createFraudProofFamilyL1ObservationPort: (
      input: Parameters<
        typeof actual.createFraudProofFamilyL1ObservationPort
      >[0],
    ) =>
      actual.createFraudProofFamilyRawL1ObservationPort({
        ...input,
        authority: hooks.authority as Parameters<
          typeof actual.createFraudProofFamilyRawL1ObservationPort
        >[0]["authority"],
      }),
  };
});

import {
  INSTALLED_OUTPUT_REFERENCE as OUTPUT_REFERENCE,
  runInstalled,
} from "./support/script-decode-installed-run.js";
import {
  MAX_RECORD_AUTH_TIMELOCK_MS,
  maximumDelayChainReferenceScript,
  plutusReferenceOutput,
  referenceScriptSubject,
} from "./support/script-decode-plutus-max-shape.js";

describe("script-decode record through the installed watcher application (max reference script)", () => {
  it("convicts the maximum undecodable reference script (kind 1), every record action funded by the watcher", async () => {
    const run = await runInstalled(
      {
        ...OUTPUT_REFERENCE,
        referenceScriptAuthTimelockMs: MAX_RECORD_AUTH_TIMELOCK_MS,
        nativeTx: () =>
          referenceScriptSubject(
            plutusReferenceOutput(maximumDelayChainReferenceScript()),
          ).nativeTx,
      },
      hooks,
    );
    expect(run.convicted).toBe(true);
  }, 3_600_000);
});
