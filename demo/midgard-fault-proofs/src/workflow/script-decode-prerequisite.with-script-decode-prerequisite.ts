import type { FraudProofCatalogueCategoryName } from "@al-ft/midgard-sdk/core";

import { WorkflowActionChangedError } from "./action-changed.js";
import { sameJson } from "./identity.js";
import {
  type FraudProofFamilyWorkflowAdapter,
  type FraudProofWorkflowPreflight,
} from "./orchestrator.fraud-proof-family-workflow-adapter.js";
import { workflowProofMaterialsHolder } from "./proof-materials-view.holder.js";
import { isScriptDecodePrerequisiteAction } from "./script-decode-prerequisite.actions.js";
import type { ScriptDecodePrerequisitePort } from "./script-decode-prerequisite.port.js";
import {
  bindWorkflowPreflightTransaction,
  LOCAL_UPLC_EVALUATOR,
  type LocallyEvaluatedTransaction,
  requireReferenceOnlyScriptWitnesses,
  submitCapturedTransaction,
} from "./transaction-boundary.js";

const cacheKey = (workflowId: string, actionId: string): string =>
  `${workflowId}\u0000${actionId}`;

/**
 * Records the script decode a family's proof needs before its first proof
 * action: each Stage, Bind, Walk and Finish is an action of the workflow,
 * funded, submitted and followed like any other. No base action is
 * preflighted while the record is incomplete.
 */
export const withScriptDecodePrerequisite = <
  Category extends FraudProofCatalogueCategoryName,
>({
  category,
  base,
  prerequisite,
}: {
  readonly category: Category;
  readonly base: FraudProofFamilyWorkflowAdapter;
  readonly prerequisite: ScriptDecodePrerequisitePort<Category>;
}): FraudProofFamilyWorkflowAdapter => {
  if (base.category !== category || prerequisite.category !== category) {
    throw new Error(`${category} script decode prerequisite changed identity`);
  }
  const prepared = new Map<
    string,
    Readonly<{ transaction: LocallyEvaluatedTransaction }>
  >();
  const adapter: FraudProofFamilyWorkflowAdapter = {
    category,
    prepare: async (input) => await base.prepare(input),
    ...(base.prepareRaw === undefined ? {} : { prepareRaw: base.prepareRaw }),
    // The base names its own actions' alarm; this wrapper's own pause on
    // the shortfall itself.
    ...(base.unfunded === undefined
      ? {}
      : {
          unfunded: async (context) =>
            isScriptDecodePrerequisiteAction(context.action)
              ? context.shortfall
              : ((await base.unfunded?.(context)) ?? context.shortfall),
        }),
    observe: async (context) => {
      const observed = await base.observe(context);
      if (observed.kind !== "action_required") {
        return observed;
      }
      const holder = workflowProofMaterialsHolder(context);
      const inspection = await prerequisite.inspect({
        headerHash: context.identity.target.headerHash,
        holder,
        baseAction: observed.action,
        artifact: context.artifact,
      });
      if (inspection.kind === "required")
        return { kind: "action_required", action: inspection.action };
      return inspection.kind === "pending"
        ? { kind: "pending", reason: inspection.reason }
        : observed;
    },
    preflight: async (context) => {
      const headerHash = context.identity.target.headerHash;
      if (!isScriptDecodePrerequisiteAction(context.action)) {
        const inspection = await prerequisite.inspect({
          headerHash,
          holder: workflowProofMaterialsHolder(context),
          baseAction: context.action,
          artifact: context.artifact,
        });
        if (inspection.kind === "required" || inspection.kind === "pending") {
          throw new WorkflowActionChangedError(
            `${category} proof step cannot bypass its script decode record`,
          );
        }
        return await base.preflight(context);
      }
      const observed = await base.observe(context);
      if (observed.kind !== "action_required") {
        throw new WorkflowActionChangedError(
          `${category} script decode prerequisite has no base action`,
        );
      }
      const inspection = await prerequisite.inspect({
        headerHash,
        holder: workflowProofMaterialsHolder(context),
        baseAction: observed.action,
        artifact: context.artifact,
      });
      if (
        inspection.kind !== "required" ||
        !sameJson(inspection.action, context.action)
      ) {
        throw new WorkflowActionChangedError(
          `${category} script decode prerequisite differs from current requirement`,
        );
      }
      const key = cacheKey(context.workflowId, context.action.actionId);
      // A capture whose submission never ran (its funding was unavailable)
      // is replaced by this fresh one.
      prepared.delete(key);
      const captured = await prerequisite.capture({
        headerHash,
        holder: workflowProofMaterialsHolder(context),
        action: context.action,
        artifact: context.artifact,
      });
      requireReferenceOnlyScriptWitnesses({
        transaction: captured.transaction,
        label: `${category} script decode prerequisite`,
      });
      prepared.set(key, captured);
      return bindWorkflowPreflightTransaction(
        {
          actionId: context.action.actionId,
          txHash: captured.transaction.txHash,
          scriptExecution:
            captured.transaction.referenceScripts.length === 0
              ? "none"
              : "reference_scripts",
          localUplcEvaluation: {
            status: "passed",
            evaluator: LOCAL_UPLC_EVALUATOR,
          },
          referenceScripts: captured.transaction.referenceScripts,
        } satisfies FraudProofWorkflowPreflight,
        captured.transaction.signed,
      );
    },
    submit: async (context) => {
      if (!isScriptDecodePrerequisiteAction(context.action)) {
        return await base.submit(context);
      }
      const key = cacheKey(context.workflowId, context.action.actionId);
      const captured = prepared.get(key);
      if (
        captured === undefined ||
        captured.transaction.txHash !== context.preflight.txHash
      ) {
        throw new Error(
          `${category} script decode prerequisite has no exact captured body`,
        );
      }
      try {
        return {
          kind: "submitted",
          txHash: await submitCapturedTransaction(captured.transaction),
        };
      } finally {
        prepared.delete(key);
      }
    },
  };
  return Object.freeze(adapter);
};
