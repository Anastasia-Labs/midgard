import * as SDK from "@al-ft/midgard-sdk/fraud-proof";
import { type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";

import { type CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type { Ledger } from "../ledger-store/index.js";
import type { StateQueueMutationLeaseCoordinator } from "../remove-fraudulent-block.js";
import { type ResolvedProverSigner } from "../runtime.js";
import type { CompleteCanonicalReplayContext } from "../workflow/complete-replay.js";
import { type FamilyAssemblyContext } from "../workflow/family-definition.js";
import type { WorkflowJsonObject } from "../workflow/identity.js";
import type { FraudProofL1Source } from "../workflow/l1-source.js";
import { type TransitionDepositOpening } from "./history-opening.js";
import { captureTransitionTraceL1Events } from "./l1-events.js";
import { type TransitionProofInput } from "./proof-material.js";
import { TRANSITION_TRACE_FINAL_REFERENCE_SCRIPT_ENTRIES } from "./submit.make-transition-trace-route-spend-redeemer.js";
import { TRANSITION_TRACE_YIELD_REFERENCES } from "./yield-references.js";

export const TRANSITION_TRACE_WORKFLOW_DATUM_SCHEMAS = Object.freeze([
  SDK.FraudProofComputationThreadStepDatum,
  SDK.TransitionTraceCarriedDirectStepDatum,
  SDK.TransitionTraceCarriedDirectStepDatum,
  SDK.TransitionTraceCarriedDirectStepDatum,
  SDK.TransitionTraceCarriedDirectStepDatum,
  SDK.TransitionTraceStructuredProofCommitmentDatum,
  SDK.TransitionTraceStructuredProofCommitmentDatum,
  SDK.TransitionTraceCarriedL1EventStepDatum,
  SDK.TransitionTraceCarriedDirectStepDatum,
] as const);

export const TRANSITION_TRACE_WORKFLOW_REFERENCE_CONTRACT_NAMES = Object.freeze(
  [
    "fraudProofTransitionTrace",
    ...TRANSITION_TRACE_FINAL_REFERENCE_SCRIPT_ENTRIES,
    ...Object.values(TRANSITION_TRACE_YIELD_REFERENCES).map(
      (entry) => entry.entry,
    ),
    "computationThreadMint",
    "fraudProofMint",
    "phasMembershipWithdraw",
    "fieldPreimageCertificateMint",
    "stateQueueSpend",
  ],
);

export type Prepared = Readonly<{
  proof: TransitionProofInput;
  artifact: WorkflowJsonObject;
  references: readonly UTxO[];
  depositPolicyId: string;
  depositOpening?: TransitionDepositOpening;
}>;

export type ReplayCell = {
  evidence?: CanonicalBlockEvidence;
  /** The classifier-admitted predecessor this run replayed against. */
  predecessor?: Ledger;
  l1Events?: Awaited<ReturnType<typeof captureTransitionTraceL1Events>>;
  prepared?: ReadonlyMap<string, Prepared>;
};

export const cells = new WeakMap<object, ReplayCell>();

export type ManifestBoundTransitionTraceWorkflowConfig = Readonly<{
  manifest: unknown;
  blueprintJson: string;
  deploymentInfo: unknown;
  headerHash: string;
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  /** Every family step/yield and shared mint witness is published before Init. */
  referenceScripts: Readonly<Record<string, UTxO>>;
  l1Source: FraudProofL1Source;
  /** The classifier-admitted context carrying the authenticated predecessor. */
  replayContext?: CompleteCanonicalReplayContext;
  stateQueueMutationLeaseCoordinator: StateQueueMutationLeaseCoordinator;
  /** Force `route_v1` Arm 1 (`StructuredCarriage`) or Arm 0 legacy; auto-selected when omitted. */
  useStructuredCarriage?: boolean;
}>;

export type TransitionRuntime = Readonly<{
  config: ManifestBoundTransitionTraceWorkflowConfig;
  cell: ReplayCell;
}>;

export type TransitionContext = FamilyAssemblyContext<
  "transitionTrace",
  "computationThreadMint" | "fraudProofMint" | "phasMembershipWithdraw",
  true,
  9,
  TransitionRuntime
>;
