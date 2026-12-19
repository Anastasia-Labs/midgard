import type { EvidenceProvenance } from "@al-ft/midgard-sdk/fraud-proof";
import { describe, expect, it } from "vitest";

import type { FraudProofWorkflowTerminal } from "../src/workflow/identity.js";
import {
  LINEAR_FAMILY_CATEGORIES,
  linearFamilySpec,
} from "../src/workflow/linear-family-spec.js";
import { linearFamilyObservation } from "../src/workflow/linear-family-state.js";

const hash = (byte: string): string => byte.repeat(32);
const headerHash = "ab".repeat(28);
const outRef = (byte: string, index = 0): string => `${hash(byte)}#${index}`;
const provenance: EvidenceProvenance = {
  trustClass: "authenticated_cardano_l1",
  sourceId: "local-kupmios/kupo+ogmios",
  grade: "security",
};

const terminal = (
  category: (typeof LINEAR_FAMILY_CATEGORIES)[number],
  removalTxHash = hash("55"),
  proofOutRef = outRef("44"),
): FraudProofWorkflowTerminal => ({
  schemaVersion: "midgard-fraud-proof-workflow-terminal-v1",
  category,
  headerHash,
  proofToken: {
    unit: "11".repeat(28) + "22".repeat(28),
    outRef: proofOutRef,
    createdByTxHash: hash("44"),
    retainedAtFinalState: true,
  },
  correction: {
    removalTxHash,
    removedStateQueueOutRef: outRef("33"),
    fraudulentHeaderAbsent: true,
    referencedProofTokenOutRef: proofOutRef,
  },
  economics: {
    operatorCredential: "66".repeat(28),
    proverCredential: "77".repeat(28),
    operatorBondInputOutRef: outRef("88"),
    operatorBondInputLovelace: "1000000000",
    slashedLovelace: "500000000",
    proverRewardOutputOutRef: outRef("99"),
    proverRewardLovelace: "250000000",
    removalFeeLovelace: "500000000",
    duplicateRewardAbsent: true,
  },
  observedAt: {
    slot: "1000",
    blockHash: hash("aa"),
    confirmationDepth: 30,
  },
});

describe("production linear family authenticated state machine V1", () => {
  it("refuses missing-signature because step-04 is a cursor-driven self-loop", () => {
    expect(LINEAR_FAMILY_CATEGORIES).not.toContain("missingSignature");
    expect(() =>
      linearFamilySpec("missingSignature" as "daHashPreimage"),
    ).toThrow("no production linear family spec");
  });

  it("content-addresses init, every exact step, and removal", () => {
    const init = linearFamilyObservation({
      category: "daHashPreimage",
      headerHash,
      provenance,
      stage: { kind: "not_started", stateQueueBlockOutRef: outRef("11") },
    });
    expect(init).toMatchObject({
      kind: "action_required",
      action: { actionId: `init:${outRef("11")}` },
    });
    const step = linearFamilyObservation({
      category: "daHashPreimage",
      headerHash,
      provenance,
      stage: {
        kind: "step",
        step: 2,
        threadOutRef: outRef("22"),
        stateQueueBlockOutRef: outRef("11"),
      },
    });
    expect(step).toMatchObject({
      kind: "action_required",
      action: {
        actionId: `step_02:${outRef("22")}:${outRef("11")}`,
      },
    });
    const removal = linearFamilyObservation({
      category: "daHashPreimage",
      headerHash,
      provenance,
      stage: {
        kind: "proof_token",
        fraudProofOutRef: outRef("44"),
        stateQueueBlockOutRef: outRef("11"),
        nextRemovalOutRef: outRef("33"),
      },
    });
    expect(removal).toMatchObject({
      kind: "action_required",
      action: {
        actionId: `remove:${outRef("33")}:${outRef("44")}:${outRef("11")}`,
      },
    });
  });

  it("rejects hostile category, step-order, provenance, and terminal substitution", () => {
    expect(() =>
      linearFamilyObservation({
        category: "daHashPreimage",
        headerHash,
        provenance,
        stage: {
          kind: "step",
          step: 3,
          threadOutRef: outRef("22"),
          stateQueueBlockOutRef: outRef("11"),
        },
      }),
    ).toThrow("outside its exact production chain");
    expect(() =>
      linearFamilyObservation({
        category: "daHashPreimage",
        headerHash,
        provenance: { ...provenance, trustClass: "operator_private_file" },
        stage: { kind: "not_started", stateQueueBlockOutRef: outRef("11") },
      }),
    ).toThrow("prohibited_trust_class");
    expect(() =>
      linearFamilyObservation({
        category: "daHashPreimage",
        headerHash,
        provenance,
        stage: {
          kind: "removed",
          terminal: terminal("minFee"),
        },
      }),
    ).toThrow("changed its category or target header");
  });
});
