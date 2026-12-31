import type * as Binding from "../../src/workflow/deployment-manifest-binding.js";
import type * as Observation from "../../src/workflow/family-l1-observation.js";

export const mockBinding = (
  actual: typeof Binding,
  hooks: { readonly binding: unknown },
) => ({
  ...actual,
  bindFraudProofWorkflowDeployment: async () => hooks.binding,
});

export const mockObservation = (
  actual: typeof Observation,
  hooks: { readonly authority: unknown },
) => ({
  ...actual,
  createFraudProofFamilyL1ObservationPort: (
    input: Parameters<typeof actual.createFraudProofFamilyL1ObservationPort>[0],
  ) =>
    actual.createFraudProofFamilyRawL1ObservationPort({
      ...input,
      authority: hooks.authority as Parameters<
        typeof actual.createFraudProofFamilyRawL1ObservationPort
      >[0]["authority"],
    }),
});
