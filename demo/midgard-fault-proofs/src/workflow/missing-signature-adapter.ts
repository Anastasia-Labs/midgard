import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type { StateQueueMutationLease } from "../remove-fraudulent-block.js";
import type { CanonicalBlockClassification } from "./classification.js";
import {
  cacheKey,
  preflightOf,
} from "./cursor-family-adapter.admit-reference-scripts.js";
import {
  FRAUD_PROOF_FAMILY_L1_OBSERVATION_PORT,
  type FraudProofFamilyL1ObservationPort,
} from "./family-l1-observation.js";
import { sameJson, type WorkflowJsonObject } from "./identity.js";
import { missingSignatureObservation } from "./missing-signature-state.js";
import {
  FRAUD_PROOF_WORKFLOW_ADAPTER,
  FRAUD_PROOF_WORKFLOW_SAFETY,
  type FraudProofFamilyWorkflowAdapter,
} from "./orchestrator.fraud-proof-family-workflow-adapter.js";
import type { FraudProofWorkflowAction } from "./orchestrator.js";
import type { ProofMaterialsHolder } from "./proof-materials-view.js";
import {
  type LocallyEvaluatedTransaction,
  submitCapturedTransaction,
} from "./transaction-boundary.js";

export const MISSING_SIGNATURE_TRANSACTION_PORT =
  "midgard-production-missing-signature-transaction-port-v1" as const;

export type MissingSignatureCapturedAction = Readonly<{
  transaction: LocallyEvaluatedTransaction;
  /** Present only when descendant removal acquired the shared queue fence. */
  mutationLease?: StateQueueMutationLease;
}>;

export interface MissingSignatureTransactionPort {
  readonly portVersion: typeof MISSING_SIGNATURE_TRANSACTION_PORT;
  readonly category: "missingSignature";
  /** Pure public-evidence preparation; no operator file/API input. */
  prepare(input: {
    readonly evidence: CanonicalBlockEvidence;
    readonly classification: Extract<
      CanonicalBlockClassification,
      { readonly decision: "fault_detected" }
    > & { readonly category: "missingSignature" };
  }): Promise<WorkflowJsonObject>;
  /**
   * Builds exactly one authenticated cursor action and returns its signed,
   * unsubmitted transaction. A step-04 scan batch and step-04 finalization use the same port;
   * the current on-chain thread datum decides which transaction is valid.
   */
  capture(input: {
    readonly action: FraudProofWorkflowAction;
    readonly artifact: WorkflowJsonObject;
    /** The workflow and objective that find proof materials for the step. */
    readonly holder: ProofMaterialsHolder;
  }): Promise<MissingSignatureCapturedAction>;
}

const CATEGORY = "missingSignature" as const;
const requiresMutationLease = (action: FraudProofWorkflowAction): boolean =>
  action.input.stage === "remove" &&
  action.input.requiresMutationLease === true;

/**
 * Workflow adapter for missing-signature's cursor-driven step 04. Chain state
 * is authoritative on every action boundary.
 */
export const createMissingSignatureWorkflowAdapter = ({
  l1,
  transactions,
}: {
  readonly l1: FraudProofFamilyL1ObservationPort<"missingSignature">;
  readonly transactions: MissingSignatureTransactionPort;
}): FraudProofFamilyWorkflowAdapter => {
  if (
    l1.portVersion !== FRAUD_PROOF_FAMILY_L1_OBSERVATION_PORT ||
    l1.category !== CATEGORY ||
    transactions.portVersion !== MISSING_SIGNATURE_TRANSACTION_PORT ||
    transactions.category !== CATEGORY
  ) {
    throw new Error("missingSignature workflow ports changed identity");
  }
  const prepared = new Map<string, MissingSignatureCapturedAction>();
  const current = async (headerHash: string) => {
    const observed = await l1.observe({ headerHash });
    return {
      observed,
      workflow: missingSignatureObservation({
        headerHash,
        provenance: observed.provenance,
        stage: observed.stage,
      }),
    };
  };

  const adapter: FraudProofFamilyWorkflowAdapter = {
    adapterVersion: FRAUD_PROOF_WORKFLOW_ADAPTER,
    category: CATEGORY,
    safety: FRAUD_PROOF_WORKFLOW_SAFETY,
    prepare: async ({ evidence, classification }) => {
      if (classification.category !== CATEGORY) {
        throw new Error(
          "missingSignature transaction port received another classification",
        );
      }
      return await transactions.prepare({
        evidence,
        classification: classification as Extract<
          CanonicalBlockClassification,
          { readonly decision: "fault_detected" }
        > & { readonly category: "missingSignature" },
      });
    },
    observe: async ({ identity }) => {
      if (identity.category !== CATEGORY) {
        throw new Error(
          "missingSignature adapter received another workflow identity",
        );
      }
      return (await current(identity.target.headerHash)).workflow;
    },
    preflight: async ({ identity, workflowId, artifact, action }) => {
      if (identity.category !== CATEGORY) {
        throw new Error("missingSignature preflight changed workflow identity");
      }
      const snapshot = await current(identity.target.headerHash);
      if (
        snapshot.workflow.kind !== "action_required" ||
        !sameJson(snapshot.workflow.action, action)
      ) {
        throw new Error(
          "missingSignature preflight action differs from authenticated current L1 state",
        );
      }
      const key = cacheKey(workflowId, action.actionId);
      if (prepared.has(key)) {
        throw new Error(
          "missingSignature preflight already has an outstanding captured body for this workflow action",
        );
      }
      const captured = await transactions.capture({
        action,
        artifact,
        holder: {
          workflowId,
          objective: {
            category: CATEGORY,
            headerHash: identity.target.headerHash,
          },
        },
      });
      if (
        requiresMutationLease(action) !==
        (captured.mutationLease !== undefined)
      ) {
        await captured.mutationLease?.fail(
          "authenticated removal topology disagreed with mutation-lease acquisition",
        );
        throw new Error(
          "missingSignature removal topology disagreed with its mutation lease",
        );
      }
      try {
        const preflight = preflightOf({
          category: CATEGORY,
          action,
          transaction: captured.transaction,
        });
        prepared.set(key, captured);
        return preflight;
      } catch (cause) {
        await captured.mutationLease?.fail(
          `preflight admission failed before submission: ${String(cause)}`,
        );
        throw cause;
      }
    },
    submit: async ({ workflowId, action, preflight }) => {
      const key = cacheKey(workflowId, action.actionId);
      const captured = prepared.get(key);
      if (
        captured === undefined ||
        captured.transaction.txHash !== preflight.txHash
      ) {
        throw new Error(
          "missingSignature submit has no exact locally evaluated captured body",
        );
      }
      try {
        return {
          kind: "submitted",
          txHash: await submitCapturedTransaction(captured.transaction),
        };
      } finally {
        prepared.delete(key);
        // The runner follows the submitted transaction on chain, so the
        // lease ends with its submission.
        await captured.mutationLease?.release();
      }
    },
  };
  return Object.freeze(adapter);
};
