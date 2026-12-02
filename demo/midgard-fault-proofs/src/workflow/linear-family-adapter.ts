import type { FraudProofCatalogueCategoryName } from "@al-ft/midgard-sdk/core";

import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type { StateQueueMutationLease } from "../remove-fraudulent-block.js";
import { WorkflowActionChangedError } from "./action-changed.js";
import type { CanonicalBlockClassification } from "./classification.js";
import type { CompleteCanonicalReplayContext } from "./complete-replay.js";
import {
  cacheKey,
  preflightOf,
} from "./cursor-family-adapter.admit-reference-scripts.js";
import {
  FRAUD_PROOF_FAMILY_L1_OBSERVATION_PORT,
  type FraudProofFamilyL1ObservationPort,
} from "./family-l1-observation.js";
import { sameJson, type WorkflowJsonObject } from "./identity.js";
import type { LinearFamilyCategory } from "./linear-family-spec.js";
import { linearFamilyObservation } from "./linear-family-state.js";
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

export const LINEAR_FAMILY_TRANSACTION_PORT =
  "midgard-production-linear-family-transaction-port-v1" as const;

export type LinearFamilyCapturedAction = Readonly<{
  transaction: LocallyEvaluatedTransaction;
  /** Present only when descendant removal acquired the shared queue fence. */
  mutationLease?: StateQueueMutationLease;
}>;

export interface LinearFamilyTransactionPort<
  Category extends LinearFamilyCategory,
> extends Pick<FraudProofFamilyWorkflowAdapter, "prepareRaw"> {
  readonly portVersion: typeof LINEAR_FAMILY_TRANSACTION_PORT;
  readonly category: Category;
  /** Pure public-evidence preparation; no operator file/API input. */
  prepare(input: {
    readonly evidence: CanonicalBlockEvidence;
    readonly replayContext?: CompleteCanonicalReplayContext;
    readonly classification: Extract<
      CanonicalBlockClassification,
      { readonly decision: "fault_detected" }
    > & { readonly category: Category };
  }): Promise<WorkflowJsonObject>;
  /**
   * Invokes the exact family builder, which returns the signed body without
   * submitting it: the body has passed local UPLC and has not reached
   * provider I/O.
   */
  capture(input: {
    readonly action: FraudProofWorkflowAction;
    readonly artifact: WorkflowJsonObject;
    /** The workflow and objective that find proof materials for the step. */
    readonly holder: ProofMaterialsHolder;
  }): Promise<LinearFamilyCapturedAction>;
}

const assertExactCurrentAction = ({
  expected,
  requested,
  category,
}: {
  readonly expected: ReturnType<typeof linearFamilyObservation>;
  readonly requested: FraudProofWorkflowAction;
  readonly category: FraudProofCatalogueCategoryName;
}): void => {
  if (
    expected.kind !== "action_required" ||
    !sameJson(expected.action, requested)
  ) {
    throw new WorkflowActionChangedError(
      `${category} preflight action differs from authenticated current L1 state`,
    );
  }
};

const requiresMutationLease = (
  category: LinearFamilyCategory,
  action: FraudProofWorkflowAction,
): boolean =>
  ((category === "fabricatedDeposit" || category === "fabricatedWithdrawal") &&
    action.input.stage === "step_04") ||
  (action.input.stage === "remove" &&
    action.input.requiresMutationLease === true);

/**
 * Shared crash-safe adapter mechanics for exact 1–4 step families. This
 * factory is intentionally not a production-runner admission boundary: a
 * fixed-category manifest-bound factory must supply the actual builder port.
 */
export const createLinearFamilyWorkflowAdapter = <
  Category extends LinearFamilyCategory,
>({
  category,
  l1,
  transactions,
}: {
  readonly category: Category;
  readonly l1: FraudProofFamilyL1ObservationPort<Category>;
  readonly transactions: LinearFamilyTransactionPort<Category>;
}): FraudProofFamilyWorkflowAdapter => {
  if (
    l1.portVersion !== FRAUD_PROOF_FAMILY_L1_OBSERVATION_PORT ||
    l1.category !== category ||
    transactions.portVersion !== LINEAR_FAMILY_TRANSACTION_PORT ||
    transactions.category !== category
  ) {
    throw new Error(`${category} linear workflow ports changed identity`);
  }
  const prepared = new Map<string, LinearFamilyCapturedAction>();
  const current = async (headerHash: string) => {
    const observed = await l1.observe({ headerHash });
    return {
      observed,
      workflow: linearFamilyObservation({
        category,
        headerHash,
        provenance: observed.provenance,
        stage: observed.stage,
      }),
    };
  };

  const adapter: FraudProofFamilyWorkflowAdapter = {
    adapterVersion: FRAUD_PROOF_WORKFLOW_ADAPTER,
    category,
    safety: FRAUD_PROOF_WORKFLOW_SAFETY,
    prepare: async ({ evidence, replayContext, classification }) => {
      if (classification.category !== category) {
        throw new Error(
          `${category} transaction port received another classification`,
        );
      }
      return await transactions.prepare({
        evidence,
        ...(replayContext === undefined ? {} : { replayContext }),
        classification: classification as Extract<
          CanonicalBlockClassification,
          { readonly decision: "fault_detected" }
        > & { readonly category: Category },
      });
    },
    prepareRaw: transactions.prepareRaw,
    observe: async ({ identity }) => {
      if (identity.category !== category) {
        throw new Error(
          `${category} adapter received another workflow identity`,
        );
      }
      return (await current(identity.target.headerHash)).workflow;
    },
    preflight: async ({ identity, workflowId, artifact, action }) => {
      if (identity.category !== category) {
        throw new Error(`${category} preflight changed workflow identity`);
      }
      const snapshot = await current(identity.target.headerHash);
      assertExactCurrentAction({
        expected: snapshot.workflow,
        requested: action,
        category,
      });
      const key = cacheKey(workflowId, action.actionId);
      if (prepared.has(key)) {
        throw new Error(
          `${category} preflight already has an outstanding captured body for this workflow action`,
        );
      }
      const request = {
        action,
        artifact,
        holder: {
          workflowId,
          objective: { category, headerHash: identity.target.headerHash },
        },
      };
      const captured = await transactions.capture(request);
      if (
        requiresMutationLease(category, action) !==
        (captured.mutationLease !== undefined)
      ) {
        await captured.mutationLease?.fail(
          "authenticated removal topology disagreed with mutation-lease acquisition",
        );
        throw new Error(
          `${category} removal topology disagreed with its mutation lease`,
        );
      }
      try {
        const preflight = preflightOf({
          action,
          transaction: captured.transaction,
          category,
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
          `${category} submit has no exact locally evaluated captured body`,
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
