import type { AvailabilityResponseAdmissionPolicy } from "@al-ft/midgard-core";

import type { CommitteePromiseCausalAuthority } from "./promise-causal-policy.js";

export type CommitteePromiseRuntimeBinding = Readonly<{
  deploymentFingerprint: string;
  actorId: string;
  protocolDigest: string;
  runtimeBuildDigest: string;
  resourceProfileDigest: string;
}>;
export type CommitteePromiseWorkload = Readonly<{
  retainedPayloadBytes: number;
  outstandingPromises: number;
  tranches: number;
  publications: number;
  walletInputs: number;
  journalEntries: number;
  challengeRecords: number;
  storeRecords: number;
  storeEncodedBytes: number;
}>;
export type CommitteePromiseStageEnforcement = Readonly<{
  stage: string;
  implementationDigest: string;
  refusalCapMs: number;
  /** The installed adapter reports this; artifact declarations do not suffice. */
  mode: "abort_and_fence" | "late_result_fence";
}>;
export type CommitteePromiseRuntimePolicyStatus =
  | Readonly<{ status: "unavailable"; reason: string }>
  | Readonly<{ status: "conditional"; policyId: string; envelopeId: string }>;
export type CommitteePromiseRuntimePolicyAuthority = Readonly<{
  binding?: CommitteePromiseRuntimeBinding;
  causal?: CommitteePromiseCausalAuthority;
  envelope?: (
    workload: CommitteePromiseWorkload,
  ) => Readonly<{ id: string; envelopeId: string }> | undefined;
  status: () => CommitteePromiseRuntimePolicyStatus;
  /** Full restorable demand, including each explicitly adopted failed attempt. */
  futureIntentRows?: (workload: CommitteePromiseWorkload) => number | undefined;
  policy: (
    workload: CommitteePromiseWorkload,
  ) => AvailabilityResponseAdmissionPolicy | undefined;
  /** Sticky for this adopted capability: healthy polling cannot clear a breach. */
  breach: (reason: string) => void;
}>;
