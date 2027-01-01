import {
  forcedVerdictSubject,
  InputSetUniquenessVerdictSubjectSchema,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { INPUT_SET_UNIQUENESS_WRONGFUL_REJECTION_VIOLATION_ID } from "../src/input-set-uniqueness/replay.js";
import {
  INPUT_SET_UNIQUENESS_FORCED_ARTIFACT,
  InputSetUniquenessForcedSourceSchema,
} from "../src/workflow/input-set-uniqueness.admit-accepted-input-set-uniqueness-artifact.js";
import { admitInputSetUniquenessForcedArtifact } from "../src/workflow/input-set-uniqueness.admit-input-set-uniqueness-forced-artifact.js";
import { makeHeader } from "./support/emulator/header-fixtures.js";
import { singleForcedLeafMembership } from "./support/forced-leaf-membership.js";
import {
  buildInputSetUniquenessFixture,
  isuOutRef,
} from "./support/input-set-uniqueness-emulator.build-input-set-uniqueness-fixture.js";

const makeArtifact = async () => {
  const fixture = await buildInputSetUniquenessFixture({
    spendInputs: [isuOutRef("11", 0)],
    referenceInputs: [isuOutRef("22", 0)],
    validity: "TxIsInvalid",
  });
  const key = { transactionId: "33".repeat(32), outputIndex: 0n };
  const reason = {
    DuplicateInput: {
      first_field_index: 0n,
      first_item_index: 0n,
      second_field_index: 1n,
      second_item_index: 0n,
    },
  } as const;
  const leaf = {
    tx_id: fixture.nativeTxId,
    submitted_source: fixture.forcedSource,
    verdict: { ForcedTxInvalid: { reason } },
  } as const;
  const { root, membership } = await singleForcedLeafMembership(key, leaf);
  const header = {
    ...makeHeader("44".repeat(28), 1_000),
    forcedTransactionsRoot: root.root,
  };
  const subject = forcedVerdictSubject({
    transactionId: fixture.nativeTxId,
    sourceKey: key,
    rejectionReason: reason,
  });
  return {
    schemaVersion: INPUT_SET_UNIQUENESS_FORCED_ARTIFACT,
    headerHash: "55".repeat(28),
    detectionId: `${INPUT_SET_UNIQUENESS_WRONGFUL_REJECTION_VIOLATION_ID}:forced:0:${fixture.nativeTxId}`,
    position: 0,
    forcedIndex: 0,
    transactionId: fixture.nativeTxId,
    subjectCbor: Data.to(
      subject as never,
      InputSetUniquenessVerdictSubjectSchema as never,
    ),
    nativeTxCompactCbor: fixture.forcedSource.compact_cbor,
    spendInputItemCbors: fixture.spendInputItemCbors,
    referenceInputItemCbors: fixture.referenceInputItemCbors,
    forcedSourceCbor: Data.to(
      {
        header,
        membership,
      } as never,
      InputSetUniquenessForcedSourceSchema as never,
    ),
  } as const;
};

describe("production input-set-uniqueness forced authority", () => {
  it("admits a journal artifact only after re-deriving the complete forced subject and unique union", async () => {
    const artifact = await makeArtifact();
    const admitted = admitInputSetUniquenessForcedArtifact(artifact);
    expect(admitted.sourceKind).toBe("forced");
    expect(admitted.spendPlan).not.toBeNull();
    expect(admitted.referencePlan).not.toBeNull();
    expect(() =>
      admitInputSetUniquenessForcedArtifact({
        ...artifact,
        referenceInputItemCbors: artifact.spendInputItemCbors,
      }),
    ).toThrow(/not unique/);
    expect(() =>
      admitInputSetUniquenessForcedArtifact({
        ...artifact,
        nativeTxCompactCbor: "00",
      }),
    ).toThrow(/subject\/source changed/);
  });
});
