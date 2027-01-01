import { toUnit, type UTxO } from "@lucid-evolution/lucid";

import type { CanonicalBlockEvidence } from "../../src/evidence/canonical-block-evidence.js";
import type { CursorFamilyTransactionPort } from "../../src/workflow/cursor-family-adapter.admit-reference-scripts.js";
import { createCursorFamilyWorkflowAdapter } from "../../src/workflow/cursor-family-adapter.create-cursor-family-workflow-adapter.js";
import type { CursorFamilySpec } from "../../src/workflow/cursor-family-state.js";
import { type FraudProofFamilyL1ObservationPort } from "../../src/workflow/family-l1-observation.js";
import {
  computeFraudProofWorkflowId,
  type FraudProofWorkflowIdentity,
} from "../../src/workflow/identity.js";
import type { DirectWalkHarness } from "./direct-walk-emulator.js";

/**
 * Drives the installed cursor adapter from Init until removal is the next
 * action, with a fresh adapter and a re-read artifact after each broadcast,
 * over an L1 observation of the emulator. Returns the stages visited and the
 * proof token's unit.
 */
export const driveInstalledCursorToRemoval = async <
  Category extends
    | "executionNativeScriptInvalid"
    | "executionSourceScriptDecoding",
>({
  harness: h,
  setup,
  evidence,
  port,
  artifact,
  identity,
  spec,
}: {
  readonly harness: DirectWalkHarness;
  readonly setup: {
    readonly headerHash: string;
    readonly fraudulentBlockOutRef: string;
  };
  readonly evidence: CanonicalBlockEvidence;
  readonly port: CursorFamilyTransactionPort<Category>;
  readonly artifact: unknown;
  readonly identity: FraudProofWorkflowIdentity;
  readonly spec: CursorFamilySpec<Category>;
}): Promise<{ readonly stages: string[]; readonly proofUnit: string }> => {
  const workflowId = computeFraudProofWorkflowId(identity);
  const threadUnit = toUnit(
    h.direct.computationThread.policyId,
    h.category.categoryId + setup.headerHash,
  );
  const proofUnit = toUnit(
    h.direct.fraudProof.policyId,
    h.category.categoryId + setup.headerHash,
  );
  const outRef = (utxo: UTxO) =>
    `${utxo.txHash}#${utxo.outputIndex.toString()}`;
  const confirmed = new Set<string>();
  const l1: FraudProofFamilyL1ObservationPort<Category> = {
    category: spec.category,
    publications: {} as never,
    observeHeader: async () => evidence.observation,
    transactionConfirmed: async ({ txHash }) => confirmed.has(txHash),
    observe: async () => {
      const provenance = {
        trustClass: "authenticated_cardano_l1",
        sourceId: "lucid-emulator",
        grade: "security",
      } as const;
      for (const [index, step] of h.direct.steps.entries()) {
        const outputs = await h.proverLucid.utxosAtWithUnit(
          step.spendingScriptAddress,
          threadUnit,
        );
        if (outputs.length === 1)
          return {
            provenance,
            stage: {
              kind: "step",
              step: index + 1,
              threadOutRef: outRef(outputs[0]!),
              stateQueueBlockOutRef: setup.fraudulentBlockOutRef,
            },
          } as never;
      }
      const proofs = await h.proverLucid.utxosAtWithUnit(
        h.direct.fraudProof.spendingScriptAddress,
        proofUnit,
      );
      if (proofs.length === 1)
        return {
          provenance,
          stage: {
            kind: "proof_token",
            fraudProofOutRef: outRef(proofs[0]!),
            stateQueueBlockOutRef: setup.fraudulentBlockOutRef,
            nextRemovalOutRef: setup.fraudulentBlockOutRef,
          },
        };
      return {
        provenance,
        stage: {
          kind: "not_started",
          stateQueueBlockOutRef: setup.fraudulentBlockOutRef,
        },
      };
    },
  };
  const adapter = () =>
    createCursorFamilyWorkflowAdapter({
      spec,
      l1,
      transactions: port,
    });
  const stages: string[] = [];
  for (let n = 0; n < 120; n++) {
    const restored = JSON.parse(JSON.stringify(artifact));
    const context = {
      identity,
      workflowId,
      artifact: restored,
    };
    const current = adapter();
    const observation = await current.observe(context);
    if (observation.kind !== "action_required")
      throw new Error("missing action");
    const action = observation.action;
    stages.push(String(action.input.stage));
    if (action.input.stage === "remove") break;
    const preflight = await current.preflight({ ...context, action });
    await current.submit({ ...context, action, preflight });
    h.emulator.awaitBlock();
    confirmed.add(preflight.txHash);
  }
  return { stages, proofUnit };
};
