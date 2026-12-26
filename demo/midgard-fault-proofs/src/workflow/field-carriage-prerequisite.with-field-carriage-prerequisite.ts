import type { FraudProofCatalogueCategoryName } from "@al-ft/midgard-sdk/core";

import { WorkflowActionChangedError } from "./action-changed.js";
import { type FieldCarriagePrerequisitePort } from "./field-carriage-prerequisite.field-carriage-prerequisite-port.js";
import { isCarriagePrerequisiteAction } from "./field-carriage-prerequisite.requirement-identity.js";
import { sameJson } from "./identity.js";
import {
  type FraudProofFamilyWorkflowAdapter,
  type FraudProofWorkflowAction,
  type FraudProofWorkflowPreflight,
} from "./orchestrator.fraud-proof-family-workflow-adapter.js";
import type { ProofMaterialsHolder } from "./proof-materials-view.js";
import {
  bindWorkflowPreflightTransaction,
  LOCAL_UPLC_EVALUATOR,
  type LocallyEvaluatedTransaction,
  requireReferenceOnlyScriptWitnesses,
  submitCapturedTransaction,
} from "./transaction-boundary.js";

const cacheKey = (workflowId: string, actionId: string): string =>
  `${workflowId}\u0000${actionId}`;

type CarriageLayer = Readonly<{
  prerequisite: FieldCarriagePrerequisitePort<FraudProofCatalogueCategoryName>;
  isOwnAction: (action: FraudProofWorkflowAction) => boolean;
}>;

type CarriageStack = Readonly<{
  rootBase: FraudProofFamilyWorkflowAdapter;
  layers: readonly CarriageLayer[];
}>;

const carriageStacks = new WeakMap<
  FraudProofFamilyWorkflowAdapter,
  CarriageStack
>();

const isAnyCarriagePrerequisiteAction = (
  action: FraudProofWorkflowAction,
): boolean =>
  isCarriagePrerequisiteAction(action, false) ||
  isCarriagePrerequisiteAction(action, true);

// The workflow, and the objective it serves, that the step's needs belong to.
const holderOf = (
  workflowId: string,
  category: string,
  headerHash: string,
): ProofMaterialsHolder => ({
  workflowId,
  objective: { category, headerHash },
});

/** Adds field publication/certification in front of a family adapter. */
export const withFieldCarriagePrerequisite = <
  Category extends FraudProofCatalogueCategoryName,
>({
  category,
  base,
  prerequisite,
  rawDatum = false,
}: {
  readonly category: Category;
  readonly base: FraudProofFamilyWorkflowAdapter;
  readonly prerequisite: FieldCarriagePrerequisitePort<Category>;
  readonly rawDatum?: boolean;
}): FraudProofFamilyWorkflowAdapter => {
  if (base.category !== category || prerequisite.category !== category) {
    throw new Error(`${category} field prerequisite ports changed identity`);
  }
  const existing = carriageStacks.get(base);
  const rootBase = existing === undefined ? base : existing.rootBase;
  const currentLayer: CarriageLayer = Object.freeze({
    prerequisite,
    isOwnAction: (action: FraudProofWorkflowAction) =>
      isCarriagePrerequisiteAction(action, rawDatum),
  });
  const layers: readonly CarriageLayer[] = Object.freeze(
    existing === undefined
      ? [currentLayer]
      : [...existing.layers, currentLayer],
  );
  const prepared = new Map<
    string,
    Readonly<{ transaction: LocallyEvaluatedTransaction }>
  >();
  const delegatedCarriageKeys = new Set<string>();
  const adapter: FraudProofFamilyWorkflowAdapter = {
    category,
    prepare: async (input) => await rootBase.prepare(input),
    ...(rootBase.prepareRaw === undefined
      ? {}
      : { prepareRaw: rootBase.prepareRaw }),
    // The base names its own actions' alarm; this wrapper's own pause on
    // the shortfall itself.
    ...(rootBase.unfunded === undefined
      ? {}
      : {
          unfunded: async (context) =>
            layers.some((layer) => layer.isOwnAction(context.action))
              ? context.shortfall
              : ((await rootBase.unfunded?.(context)) ?? context.shortfall),
        }),
    observe: async (context) => {
      const observed = await rootBase.observe(context);
      if (
        observed.kind !== "action_required" ||
        isAnyCarriagePrerequisiteAction(observed.action)
      ) {
        return observed;
      }
      const step = {
        headerHash: context.identity.target.headerHash,
        holder: holderOf(
          context.workflowId,
          category,
          context.identity.target.headerHash,
        ),
        baseAction: observed.action,
        artifact: context.artifact,
      };
      for (const layer of layers) {
        const inspection = await layer.prerequisite.inspect(step);
        if (inspection.kind === "required") {
          return { kind: "action_required", action: inspection.action };
        }
        if (inspection.kind === "pending") {
          return { kind: "pending", reason: inspection.reason };
        }
      }
      return observed;
    },
    preflight: async (context) => {
      if (!isAnyCarriagePrerequisiteAction(context.action)) {
        const step = {
          headerHash: context.identity.target.headerHash,
          holder: holderOf(
            context.workflowId,
            category,
            context.identity.target.headerHash,
          ),
          baseAction: context.action,
          artifact: context.artifact,
        };
        for (const layer of layers) {
          const inspection = await layer.prerequisite.inspect(step);
          if (inspection.kind === "required" || inspection.kind === "pending") {
            throw new WorkflowActionChangedError(
              `${category} proof step cannot bypass authenticated field carriage`,
            );
          }
        }
        return await rootBase.preflight(context);
      }
      const key = cacheKey(context.workflowId, context.action.actionId);
      const observed = await rootBase.observe(context);
      if (
        observed.kind === "action_required" &&
        isAnyCarriagePrerequisiteAction(observed.action)
      ) {
        const delegated = await rootBase.preflight(context);
        delegatedCarriageKeys.add(key);
        return delegated;
      }
      if (observed.kind !== "action_required") {
        throw new WorkflowActionChangedError(
          `${category} field prerequisite has no base action`,
        );
      }
      const step = {
        headerHash: context.identity.target.headerHash,
        holder: holderOf(
          context.workflowId,
          category,
          context.identity.target.headerHash,
        ),
        baseAction: observed.action,
        artifact: context.artifact,
      };
      let targetLayer: CarriageLayer | undefined;
      for (const layer of layers) {
        const inspection = await layer.prerequisite.inspect(step);
        if (inspection.kind === "pending") {
          throw new WorkflowActionChangedError(
            `${category} field prerequisite differs from current requirement`,
          );
        }
        if (inspection.kind === "required") {
          if (
            layer.isOwnAction(context.action) &&
            sameJson(inspection.action, context.action)
          ) {
            targetLayer = layer;
            break;
          }
          throw new WorkflowActionChangedError(
            `${category} field prerequisite differs from current requirement`,
          );
        }
      }
      if (targetLayer === undefined) {
        throw new WorkflowActionChangedError(
          `${category} field prerequisite differs from current requirement`,
        );
      }
      if (prepared.has(key)) {
        throw new Error(
          `${category} field prerequisite already captured this action`,
        );
      }
      const captured = await targetLayer.prerequisite.capture({
        headerHash: context.identity.target.headerHash,
        holder: holderOf(
          context.workflowId,
          category,
          context.identity.target.headerHash,
        ),
        action: context.action,
        artifact: context.artifact,
      });
      requireReferenceOnlyScriptWitnesses({
        transaction: captured.transaction,
        label: `${category} field prerequisite`,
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
      const key = cacheKey(context.workflowId, context.action.actionId);
      const captured = prepared.get(key);
      if (captured !== undefined) {
        if (captured.transaction.txHash !== context.preflight.txHash) {
          throw new Error(
            `${category} field prerequisite has no exact captured body`,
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
      }
      if (!isAnyCarriagePrerequisiteAction(context.action)) {
        return await rootBase.submit(context);
      }
      if (delegatedCarriageKeys.has(key)) {
        try {
          return await rootBase.submit(context);
        } finally {
          delegatedCarriageKeys.delete(key);
        }
      }
      throw new Error(
        `${category} field prerequisite has no exact captured body`,
      );
    },
  };
  const frozen = Object.freeze(adapter);
  carriageStacks.set(frozen, Object.freeze({ rootBase, layers }));
  return frozen;
};
