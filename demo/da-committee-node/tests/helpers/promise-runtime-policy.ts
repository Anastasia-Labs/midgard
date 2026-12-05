import type { AvailabilityResponseAdmissionPolicy } from "@al-ft/midgard-core";

import type {
  CommitteePromiseRuntimeBinding,
  CommitteePromiseRuntimePolicyAuthority,
  CommitteePromiseWorkload,
} from "../../src/availability/promise-runtime-policy.js";

const workloadCaps: CommitteePromiseWorkload = {
  retainedPayloadBytes: 10000000,
  outstandingPromises: 100,
  tranches: 100,
  publications: 10000,
  walletInputs: 100,
  journalEntries: 100,
  challengeRecords: 100,
  storeRecords: 10000,
  storeEncodedBytes: 10000000,
};

/** Fixed-policy authority stub; never loaded by production factories. */
export const testPromiseRuntimePolicy = (
  policy: AvailabilityResponseAdmissionPolicy,
  binding?: Partial<CommitteePromiseRuntimeBinding>,
): Readonly<{ authority: CommitteePromiseRuntimePolicyAuthority }> => {
  const digest = "ab".repeat(32);
  let breached: string | undefined;
  const authority: CommitteePromiseRuntimePolicyAuthority = {
    binding: {
      deploymentFingerprint: "ab".repeat(28),
      actorId: "cd".repeat(28),
      protocolDigest: digest,
      runtimeBuildDigest: digest,
      resourceProfileDigest: digest,
      ...binding,
    },
    status: () =>
      breached === undefined
        ? {
            status: "conditional",
            policyId: policy.id,
            envelopeId: policy.envelopeId,
          }
        : {
            status: "unavailable",
            reason: `runtime_policy_breached:${breached}`,
          },
    policy: (workload) =>
      breached === undefined &&
      (Object.keys(workloadCaps) as (keyof CommitteePromiseWorkload)[]).every(
        (key) =>
          Number.isSafeInteger(workload[key]) &&
          workload[key] >= 0 &&
          workload[key] <= workloadCaps[key],
      )
        ? policy
        : undefined,
    futureIntentRows: (workload) =>
      breached === undefined
        ? workload.publications +
          workload.tranches +
          workload.outstandingPromises
        : undefined,
    breach: (reason) => {
      breached = reason;
    },
  };
  return { authority };
};
