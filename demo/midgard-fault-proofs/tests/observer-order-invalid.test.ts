import {
  computeMidgardNativeTxId,
  encodeMidgardFieldPreimage,
  encodeMidgardNativeTxCanonical,
  materializeMidgardNativeTxFromCanonical,
  midgardFieldCommitment,
} from "@al-ft/midgard-core";
import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";
import { describe, expect, it } from "vitest";

import type { CanonicalBlockEvidence } from "../src/evidence/canonical-block-evidence.js";
import {
  admitObserverOrderInvalidArtifact,
  buildObserverOrderInvalidArtifact,
} from "../src/observer-order-invalid/artifact.js";
import {
  classifyObserverOrderInvalidFinding,
  observerOrderInvalidEvidenceCloses,
  prepareObserverOrderInvalidEvidence,
  scanObserverOrderInvalid,
} from "../src/observer-order-invalid/family.js";
import {
  detectObserverOrderInvalidCompleteReplay,
  OBSERVER_ORDER_INVALID_VIOLATION_ID,
  type ObserverOrderInvalidReplayDetection,
  selectCanonicalObserverOrderInvalidDetection,
} from "../src/observer-order-invalid/replay.js";
import {
  encodeObserverOrderWalkCheckpoint,
  hashObserverOrderWalkCheckpoint,
  planObserverOrderInvalidStagedWalk,
} from "../src/observer-order-invalid/staged-plan.js";
import { acceptedTransactionSubject } from "../src/workflow/detection-subject.js";
import {
  l2TransactionSourceCbor as l2TransactionSourceCborV1,
  makeNativeTx,
} from "./support/emulator/native-tx.js";

const txId = "00".repeat(31).concat("01");
const observer = (byte: number) => Buffer.alloc(28, byte);
const accepted = acceptedVerdictSubject(txId);
const rejected = (observerIndex: bigint | number) =>
  forcedVerdictSubject({
    transactionId: txId,
    sourceKey: { transactionId: "11".repeat(32), outputIndex: 0n },
    rejectionReason: {
      ObserverOrderInvalid: { observer_index: BigInt(observerIndex) },
    },
  });
const evidence = (
  subject: typeof accepted,
  values: readonly Buffer[],
  observerIndex: bigint | number,
) => {
  const field = encodeMidgardFieldPreimage(values);
  return prepareObserverOrderInvalidEvidence({
    finding: { subject, observerIndex: BigInt(observerIndex) },
    fieldPreimage: field,
    committedFieldHashHex: midgardFieldCommitment(field).toString("hex"),
  });
};

describe("observerOrderInvalid V1 semantics", () => {
  it.each([
    ["first", [observer(2), observer(1)], 1],
    ["middle", [observer(1), observer(3), observer(2)], 2],
    ["last", [observer(1), observer(2), observer(3), observer(3)], 3],
    ["duplicate", [observer(1), observer(1)], 1],
  ] as const)("proves the %s offending position", (_label, values, index) => {
    const prepared = evidence(accepted, values, index);
    expect(prepared.violation).toBe(true);
    expect(observerOrderInvalidEvidenceCloses(prepared)).toBe(true);
  });
  it("proves an exact wrongful-rejection contradiction", () => {
    const prepared = evidence(
      rejected(2),
      [observer(1), observer(2), observer(3)],
      2,
    );
    expect(prepared.violation).toBe(false);
    expect(observerOrderInvalidEvidenceCloses(prepared)).toBe(true);
  });
  it("refuses honest polarity and reason/coordinate substitution", () => {
    expect(
      observerOrderInvalidEvidenceCloses(
        evidence(accepted, [observer(1), observer(2)], 1),
      ),
    ).toBe(false);
    expect(
      observerOrderInvalidEvidenceCloses(
        evidence(rejected(1), [observer(2), observer(1)], 1),
      ),
    ).toBe(false);
    expect(() =>
      classifyObserverOrderInvalidFinding({
        subject: rejected(2),
        observerIndex: 1n,
      }),
    ).toThrow(/coordinate changed/u);
    expect(() =>
      classifyObserverOrderInvalidFinding({
        subject: forcedVerdictSubject({
          transactionId: txId,
          sourceKey: { transactionId: "11".repeat(32), outputIndex: 0n },
          rejectionReason: { OutputNonCanonical: { output_index: 0n } },
        }),
        observerIndex: 1n,
      }),
    ).toThrow(/not ObserverOrderInvalid/u);
  });
  it("refuses committed bytes, width, range, and earlier-pair substitutions", () => {
    const field = encodeMidgardFieldPreimage([observer(1), observer(2)]);
    expect(() =>
      prepareObserverOrderInvalidEvidence({
        finding: { subject: accepted, observerIndex: 1n },
        fieldPreimage: field,
        committedFieldHashHex: "ff".repeat(32),
      }),
    ).toThrow(/do not match/u);
    expect(() =>
      scanObserverOrderInvalid([observer(1), Buffer.alloc(27)], 1n),
    ).toThrow(/28 bytes/u);
    expect(() =>
      scanObserverOrderInvalid([observer(2), observer(1), observer(3)], 2n),
    ).toThrow(/earlier/u);
    expect(() =>
      scanObserverOrderInvalid([observer(2), observer(1), observer(3)], 5n),
    ).toThrow(/earlier/u);
    expect(() =>
      classifyObserverOrderInvalidFinding({
        subject: accepted,
        observerIndex: 0n,
      }),
    ).toThrow(/later item/u);
  });
  it("contradicts a rejection naming an ordinal the strictly ordered walk never reaches", () => {
    // Past the end: the walk exhausts the field ordered, so nothing offends.
    const exhausted = evidence(
      rejected(5),
      [observer(1), observer(2), observer(3)],
      5,
    );
    expect(exhausted).toMatchObject({
      violation: false,
      previousObserverHex: observer(3).toString("hex"),
      observerHex: "",
    });
    expect(observerOrderInvalidEvidenceCloses(exhausted)).toBe(true);
    // The empty field: no walk at all.
    const empty = evidence(rejected(1), [], 1);
    expect(empty).toMatchObject({
      violation: false,
      previousObserverHex: "",
      observerHex: "",
    });
    expect(observerOrderInvalidEvidenceCloses(empty)).toBe(true);
    // Ordinal 0 is never the later member of an adjacent pair.
    const zero = evidence(rejected(0), [observer(7)], 0);
    expect(zero.violation).toBe(false);
    expect(observerOrderInvalidEvidenceCloses(zero)).toBe(true);
    // The same shapes never convict an accepted transaction.
    expect(
      observerOrderInvalidEvidenceCloses(
        evidence(accepted, [observer(1), observer(2)], 4),
      ),
    ).toBe(false);
  });
  it("plans an exhausted walk to the engine's end and an empty field to one scan", () => {
    const shortField = encodeMidgardFieldPreimage([observer(1), observer(2)]);
    const short = planObserverOrderInvalidStagedWalk({
      transactionId: txId,
      fieldPreimageCbor: shortField.toString("hex"),
      observerIndex: 9n,
    });
    expect(short.walk.map(({ nextItemIndex }) => nextItemIndex)).toEqual([2]);
    expect(short.violation).toBe(false);
    const empty = planObserverOrderInvalidStagedWalk({
      transactionId: txId,
      fieldPreimageCbor: encodeMidgardFieldPreimage([]).toString("hex"),
      observerIndex: 1n,
    });
    expect(empty.walk).toHaveLength(1);
    expect(empty.walk[0]).toEqual(empty.initialWalk);
    const exact = Array.from({ length: 48 }, (_, index) => observer(index + 1));
    const boundary = planObserverOrderInvalidStagedWalk({
      transactionId: txId,
      fieldPreimageCbor: encodeMidgardFieldPreimage(exact).toString("hex"),
      observerIndex: 60n,
    });
    expect(boundary.walk.map(({ nextItemIndex }) => nextItemIndex)).toEqual([
      24, 48,
    ]);
  });
  it("derives deterministic resumable scan checkpoints", () => {
    const values = Array.from({ length: 49 }, (_, index) =>
      observer(index + 1),
    );
    values[48] = observer(48);
    const field = encodeMidgardFieldPreimage(values);
    const input = {
      transactionId: txId,
      fieldPreimageCbor: field.toString("hex"),
      observerIndex: 48n,
    } as const;
    const first = planObserverOrderInvalidStagedWalk(input);
    expect(first).toEqual(planObserverOrderInvalidStagedWalk(input));
    expect(first.walk).toHaveLength(3);
    expect(encodeObserverOrderWalkCheckpoint(first.walk[0]!)[36]).toBe(3);
    expect(hashObserverOrderWalkCheckpoint(first.walk[0]!)).toMatch(
      /^[0-9a-f]{64}$/u,
    );
  });
  it("adapts every accepted coordinate into deterministic complete replay", () => {
    const transactions = [9n, 7n].map((fee, index) => {
      const base = makeNativeTx({ spendInputCbors: [], fee });
      const full = materializeMidgardNativeTxFromCanonical({
        version: base.version,
        validity: base.validity,
        body: {
          ...base.body,
          requiredObserversPreimageCbor: encodeMidgardFieldPreimage([
            observer(index + 2),
            observer(index + 1),
          ]),
        },
        witnessSet: base.witnessSet,
      });
      return {
        nodeTxId: computeMidgardNativeTxId(full).toString("hex"),
        txCbor: encodeMidgardNativeTxCanonical(full).toString("hex"),
        l2TransactionSourceCbor: l2TransactionSourceCborV1(full),
      };
    });
    const detections = detectObserverOrderInvalidCompleteReplay({
      headerHash: "22".repeat(28),
      header: { transactionsRoot: "33".repeat(32), l2TransactionCount: 2n },
      payloadEnvelopeSha256: "44".repeat(32),
      payloadSha256: "55".repeat(32),
      transactions,
      reconstruction: { forcedTransactions: [] },
      inclusionRootAuthentication: {
        sourceValuePhasRoot: "66".repeat(32),
      },
    } as unknown as CanonicalBlockEvidence);
    expect(detections.map(({ position }) => position)).toEqual([0n, 1n]);
    expect(
      detections.every(
        ({ violationId }) =>
          violationId === OBSERVER_ORDER_INVALID_VIOLATION_ID,
      ),
    ).toBe(true);
  });
  it("selects deterministically and round-trips a durable artifact", () => {
    const prepared = evidence(accepted, [observer(2), observer(1)], 1);
    const detection = (
      position: bigint,
      detectionId: string,
    ): ObserverOrderInvalidReplayDetection => ({
      ...acceptedTransactionSubject(txId),
      detectionId,
      headerHash: "22".repeat(28),
      violationId: OBSERVER_ORDER_INVALID_VIOLATION_ID,
      position,
      transactionId: txId,
      observerIndex: 1n,
      source: "accepted",
      direction: "wrongfulAcceptance",
    });
    expect(
      selectCanonicalObserverOrderInvalidDetection([
        detection(9n, "z"),
        detection(2n, "b"),
        detection(2n, "a"),
      ]).detectionId,
    ).toBe("a");
    const artifact = buildObserverOrderInvalidArtifact({
      headerHash: "22".repeat(28),
      detectionId: "observer-order-invalid:accepted:0:test:1",
      position: 0n,
      evidence: prepared,
      nativeTxCompactCbor: "80",
      witnessSetCompactCbor: "80",
      l2TransactionSourceCbor: "80",
      transactionsPhasRoot: "33".repeat(32),
      transactionMembershipCbor: "80",
    });
    expect(admitObserverOrderInvalidArtifact(artifact).evidence).toEqual(
      prepared,
    );
    expect(() =>
      admitObserverOrderInvalidArtifact({
        ...artifact,
        fieldPreimageCbor: `${artifact.fieldPreimageCbor.slice(0, -2)}ff`,
      }),
    ).toThrow(/commitment changed/u);
  });
  it.each([
    ["a negative ordinal", -1n],
    ["an ordinal past 2^53", 2n ** 53n + 1n],
    ["the codec's largest ordinal", 2n ** 64n - 1n],
    ["the codec's smallest ordinal", -(2n ** 64n)],
  ])("round-trips a forced artifact citing %s", (_label, observerIndex) => {
    const prepared = evidence(
      rejected(observerIndex),
      [observer(1), observer(2)],
      observerIndex,
    );
    const artifact = buildObserverOrderInvalidArtifact({
      headerHash: "22".repeat(28),
      detectionId: `observer-order-invalid:forced:0:${txId}:${observerIndex.toString()}`,
      position: 0n,
      evidence: prepared,
      sourceKind: "forced",
      nativeTxCompactCbor: "80",
      witnessSetCompactCbor: "80",
      l2TransactionSourceCbor: "80",
      transactionsPhasRoot: "33".repeat(32),
      transactionMembershipCbor: "80",
      forcedSourceCbor: "80",
    });
    const admitted = admitObserverOrderInvalidArtifact(
      JSON.parse(JSON.stringify(artifact)),
    );
    expect(admitted.evidence).toEqual(prepared);
    expect(admitted.evidence.observerIndex).toBe(observerIndex);
  });
  it.each([
    ["past the codec's largest ordinal", (2n ** 64n).toString()],
    ["below the codec's smallest ordinal", (-(2n ** 64n) - 1n).toString()],
    ["with a leading zero", "01"],
    ["as a number", 1],
  ])("refuses an artifact ordinal %s", (_label, observerIndex) => {
    const artifact = buildObserverOrderInvalidArtifact({
      headerHash: "22".repeat(28),
      detectionId: "observer-order-invalid:accepted:0:test:1",
      position: 0n,
      evidence: evidence(accepted, [observer(2), observer(1)], 1),
      nativeTxCompactCbor: "80",
      witnessSetCompactCbor: "80",
      l2TransactionSourceCbor: "80",
      transactionsPhasRoot: "33".repeat(32),
      transactionMembershipCbor: "80",
    });
    expect(() =>
      admitObserverOrderInvalidArtifact({ ...artifact, observerIndex }),
    ).toThrow(/observer index/u);
  });

  it("uses O(1) out-of-range and clean earlier-violation exits in Dir B while preserving Dir-A refusal", () => {
    const many = Array.from({ length: 48 }, (_, index) => observer(index + 1));
    const manyField = encodeMidgardFieldPreimage(many);
    const outOfRange = planObserverOrderInvalidStagedWalk({
      transactionId: txId,
      fieldPreimageCbor: manyField.toString("hex"),
      observerIndex: 60n,
      direction: 1n,
    });
    expect(outOfRange.walk).toHaveLength(1);
    expect(outOfRange.walk[0]).toEqual(outOfRange.initialWalk);
    expect(outOfRange.violation).toBe(false);

    const unordered = [observer(2), observer(1), observer(3)];
    const unorderedField = encodeMidgardFieldPreimage(unordered);
    const outOfRangeUnordered = evidence(rejected(5), unordered, 5);
    expect(outOfRangeUnordered.violation).toBe(false);
    expect(observerOrderInvalidEvidenceCloses(outOfRangeUnordered)).toBe(true);
    const earlierDirB = evidence(rejected(2), unordered, 2);
    expect(earlierDirB.violation).toBe(false);
    expect(observerOrderInvalidEvidenceCloses(earlierDirB)).toBe(true);
    const earlierPlan = planObserverOrderInvalidStagedWalk({
      transactionId: txId,
      fieldPreimageCbor: unorderedField.toString("hex"),
      observerIndex: 2n,
      direction: 1n,
    });
    expect(earlierPlan.walk.map(({ nextItemIndex }) => nextItemIndex)).toEqual([
      2,
    ]);
    expect(earlierPlan.violation).toBe(false);

    const multiBatch = Array.from({ length: 30 }, (_, index) =>
      observer(index + 1),
    );
    multiBatch[25] = observer(25);
    const multiBatchPlan = planObserverOrderInvalidStagedWalk({
      transactionId: txId,
      fieldPreimageCbor: encodeMidgardFieldPreimage(multiBatch).toString("hex"),
      observerIndex: 28n,
      direction: 1n,
    });
    expect(
      multiBatchPlan.walk.map(({ nextItemIndex }) => nextItemIndex),
    ).toEqual([24, 26]);
    expect(multiBatchPlan.violation).toBe(false);

    expect(() => evidence(accepted, unordered, 2)).toThrow(/earlier/u);
  });
});
