import { MidgardNativeScriptDecodingDirections } from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import {
  forcedVerdictSubject,
  nativeScriptDecodingCompoundPreBindScanState,
  nativeScriptDecodingPreBindScanState,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  admitNativeScriptDecodingWorkflowArtifact,
  prepareNativeScriptDecodingWorkflowArtifact,
} from "../src/native-script-decoding/artifact.js";
import {
  nativeScriptDecodingCompoundFaultAdmitted,
  nativeScriptDecodingScanAccusationOf,
  nativeScriptDecodingScanAccusationOrNull,
} from "../src/native-script-decoding/evidence.js";
import {
  assertNativeScriptDecodingFindingProvable,
  type NativeScriptDecodingFinding,
  NativeScriptDecodingProvability,
} from "../src/native-script-decoding/finding.js";
import { buildNativeScriptDecodingScanPlan } from "../src/native-script-decoding/scan-plan.build-native-script-decoding-scan-plan.js";
import { NativeScriptDecodingPlanRoutes } from "../src/native-script-decoding/scan-plan.native-script-decoding-plan-costs.js";
import { assertNativeScriptDecodingStep04Finalizable } from "../src/native-script-decoding/submit-native-script-decoding-step-04.js";
import { classifyCanonicalBlockViolations } from "../src/workflow/classification.classify-canonical-block-violations.js";
import { NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY } from "../src/workflow/complete-replay.resolved-output-non-canonical-complete-canonical-replay.js";
import {
  decodingCanonicalItem,
  decodingMalformedMultiChunkItem,
  decodingPlutusItem,
} from "./support/native-script-decoding-emulator.build-decoding-ledger-fixture.js";
import { nativeDecodingFixture } from "./support/native-script-decoding-retained.js";

const ORDER_KEY: SDK.OutputReference = {
  transactionId: "cd".repeat(32),
  outputIndex: 0n,
};
const H32 = "44".repeat(32);

const baseCompoundFinding = (
  overrides: Partial<NativeScriptDecodingFinding> = {},
): NativeScriptDecodingFinding => ({
  direction: 1n,
  sourceKind: 1n,
  event: {
    kind: "forcedEvent",
    orderKeyCbor: Data.to(ORDER_KEY, SDK.OutputReference),
  },
  headerHash: "aa".repeat(28),
  fraudulentBlockOutRef: `${"bb".repeat(32)}#0`,
  accusedOutpointSourceKind: 1n,
  accusedOutpointCursor: 0n,
  scanReasonClass: null,
  compoundFault: true,
  provability: NativeScriptDecodingProvability.MachineRoute,
  descriptor: {
    referenceScriptLanguage: 0,
    outputIndex: 0,
    totalLength: 64,
  },
  estimatedThreadTxCount: 8,
  ...overrides,
});

describe("native-script-decoding Wave-2 finding, evidence, scan-plan, and step-04 gates", () => {
  it("accepts Phase-7 compound findings while preserving legacy non-compound Dir B rejections", () => {
    expect(() =>
      assertNativeScriptDecodingFindingProvable(baseCompoundFinding()),
    ).not.toThrow();
    expect(() =>
      assertNativeScriptDecodingFindingProvable(
        baseCompoundFinding({ compoundFault: undefined }),
      ),
    ).toThrow(/scan-reason class/);
    expect(() =>
      assertNativeScriptDecodingFindingProvable(
        baseCompoundFinding({ scanReasonClass: 0n }),
      ),
    ).toThrow(/scanReasonClass must be null/);
    expect(() =>
      assertNativeScriptDecodingFindingProvable(
        baseCompoundFinding({ direction: 0n }),
      ),
    ).toThrow(/direction B's alone/);
    expect(() =>
      assertNativeScriptDecodingFindingProvable(
        baseCompoundFinding({
          provability: NativeScriptDecodingProvability.OutOfDomainAccusation,
          descriptor: null,
        }),
      ),
    ).toThrow(/machine route only/);
    expect(() =>
      assertNativeScriptDecodingFindingProvable(
        baseCompoundFinding({ accusedOutpointCursor: -1n }),
      ),
    ).toThrow(/in-domain outpoint/);
  });

  it("classifies direct accusations vs Phase-7 compound admissibility across phases 0..12", () => {
    expect(
      nativeScriptDecodingScanAccusationOrNull("FeeBelowMinimum"),
    ).toBeNull();
    expect(() =>
      nativeScriptDecodingScanAccusationOf("FeeBelowMinimum"),
    ).toThrow(/three decoding arms/);
    expect(
      nativeScriptDecodingScanAccusationOrNull({
        ResolvedReferenceScriptNodeLimit: { source_kind: 1n, input_index: 2n },
      }),
    ).toStrictEqual({
      scanReasonClass: 1n,
      outpointSourceKind: 1n,
      outpointCursor: 2n,
    });

    // Phase 0..7 reasons are NOT compound-admitted.
    expect(
      nativeScriptDecodingCompoundFaultAdmitted("FeeBelowMinimum", false),
    ).toBe(false);
    expect(
      nativeScriptDecodingCompoundFaultAdmitted(
        { InputNotFound: { source_kind: 0n, input_index: 0n } },
        false,
      ),
    ).toBe(false);
    expect(
      nativeScriptDecodingCompoundFaultAdmitted(
        {
          ResolvedReferenceScriptMalformed: {
            source_kind: 1n,
            input_index: 0n,
          },
        },
        false,
      ),
    ).toBe(false);
    expect(
      nativeScriptDecodingCompoundFaultAdmitted(
        {
          PlutusScriptUndecodable: { item_kind: 0n, item_index: 0n, class: 0n },
        },
        false,
      ),
    ).toBe(false);
    // NetworkIdMismatch is Phase 2 when body_network_mismatch=true, Phase 8 when false.
    expect(
      nativeScriptDecodingCompoundFaultAdmitted("NetworkIdMismatch", true),
    ).toBe(false);
    expect(
      nativeScriptDecodingCompoundFaultAdmitted("NetworkIdMismatch", false),
    ).toBe(true);
    // Phase 8..12 reasons ARE compound-admitted.
    expect(
      nativeScriptDecodingCompoundFaultAdmitted(
        {
          PlutusScriptUndecodable: { item_kind: 1n, item_index: 0n, class: 0n },
        },
        false,
      ),
    ).toBe(true);
    expect(
      nativeScriptDecodingCompoundFaultAdmitted("ValueNotPreserved", false),
    ).toBe(true);
    expect(
      nativeScriptDecodingCompoundFaultAdmitted(
        { OutputBelowMinAda: { output_index: 0n } },
        false,
      ),
    ).toBe(true);
  });

  it("plans Dir B wrong refusal class (BindMalformed & PScanRefused) and Phase-7 compound faults", () => {
    const emptyTag0 = Buffer.from("820040", "hex");
    const malformedScan = decodingMalformedMultiChunkItem();
    const canonical = decodingCanonicalItem();
    const plutus = decodingPlutusItem();
    const dirB = MidgardNativeScriptDecodingDirections.WrongfulRejection;

    // Legacy call (no scanReasonClass) preserves refusals.
    expect(() =>
      buildNativeScriptDecodingScanPlan({
        itemBytes: emptyTag0,
        direction: dirB,
      }),
    ).toThrow(/malformed at bind/);
    expect(() =>
      buildNativeScriptDecodingScanPlan({
        itemBytes: malformedScan,
        direction: dirB,
      }),
    ).toThrow(/no wrongful rejection/);

    // Direct Dir B wrong refusal class: accused NodeLimit (1n) or DepthLimit (2n)
    // over a Malformed (0) item plans cleanly.
    expect(
      buildNativeScriptDecodingScanPlan({
        itemBytes: emptyTag0,
        direction: dirB,
        scanReasonClass: 1n,
      }).route,
    ).toBe(NativeScriptDecodingPlanRoutes.BindMalformed);
    expect(() =>
      buildNativeScriptDecodingScanPlan({
        itemBytes: emptyTag0,
        direction: dirB,
        scanReasonClass: 0n,
      }),
    ).toThrow(/malformed at bind/);

    const wrongClassScan = buildNativeScriptDecodingScanPlan({
      itemBytes: malformedScan,
      direction: dirB,
      scanReasonClass: 1n,
    });
    expect(wrongClassScan.route).toBe(NativeScriptDecodingPlanRoutes.Machine);
    expect(wrongClassScan.verdict.refusalClass).toBe(0);
    expect(wrongClassScan.verdict.window).not.toBeNull();
    expect(() =>
      buildNativeScriptDecodingScanPlan({
        itemBytes: malformedScan,
        direction: dirB,
        scanReasonClass: 0n,
      }),
    ).toThrow(/no wrongful rejection/);

    // Phase-7 compound (direction = 1, scanReasonClass = null): accepts refusal,
    // rejects canonical terminal and non-native.
    const compoundPlan = buildNativeScriptDecodingScanPlan({
      itemBytes: malformedScan,
      direction: dirB,
      scanReasonClass: null,
    });
    expect(compoundPlan.route).toBe(NativeScriptDecodingPlanRoutes.Machine);
    expect(compoundPlan.verdict.refusalClass).toBe(0);
    expect(
      buildNativeScriptDecodingScanPlan({
        itemBytes: emptyTag0,
        direction: dirB,
        scanReasonClass: null,
      }).route,
    ).toBe(NativeScriptDecodingPlanRoutes.BindMalformed);
    expect(() =>
      buildNativeScriptDecodingScanPlan({
        itemBytes: canonical,
        direction: dirB,
        scanReasonClass: null,
      }),
    ).toThrow(/exact terminal/);
    expect(() =>
      buildNativeScriptDecodingScanPlan({
        itemBytes: plutus,
        direction: dirB,
        scanReasonClass: null,
      }),
    ).toThrow(/non-native/);
  });

  it("enforces step-04 finalization gates for direct wrong-class and 17-field compound states", () => {
    const directBase = nativeScriptDecodingPreBindScanState({
      direction: 1n,
      sourceKind: 1n,
      verifiedTxId: H32,
      txOrderId: Data.to(ORDER_KEY, SDK.OutputReference),
      scanReasonClass: 1n,
      priorLedgerRoot: H32,
      outpointSourceKind: 1n,
      outpointCursor: 0n,
    });
    // refCls = 0 (contradiction or Malformed != NodeLimit) passes.
    expect(() =>
      assertNativeScriptDecodingStep04Finalizable({
        ...directBase,
        refusal_class: 0n,
      }),
    ).not.toThrow();
    // refCls = 2 (DepthLimit != NodeLimit) passes.
    expect(() =>
      assertNativeScriptDecodingStep04Finalizable({
        ...directBase,
        refusal_class: 2n,
      }),
    ).not.toThrow();
    // refCls = 1 (== NodeLimit) fails.
    expect(() =>
      assertNativeScriptDecodingStep04Finalizable({
        ...directBase,
        refusal_class: 1n,
      }),
    ).toThrow(/matching accused class/);

    // 17-field compound state with Phase 12 subject passes; Phase 2 fails.
    const goodSubject = forcedVerdictSubject({
      transactionId: H32,
      sourceKey: ORDER_KEY,
      rejectionReason: "ValueNotPreserved",
    });
    const compoundGood = nativeScriptDecodingCompoundPreBindScanState({
      verifiedTxId: H32,
      txOrderId: goodSubject.source_key,
      priorLedgerRoot: H32,
      outpointSourceKind: 1n,
      outpointCursor: 0n,
      subject: goodSubject,
      bodyNetworkMismatch: false,
    });
    expect(() =>
      assertNativeScriptDecodingStep04Finalizable({
        ...compoundGood,
        refusal_class: 0n,
      }),
    ).not.toThrow();

    const badSubject = forcedVerdictSubject({
      transactionId: H32,
      sourceKey: ORDER_KEY,
      rejectionReason: "FeeBelowMinimum",
    });
    expect(() =>
      assertNativeScriptDecodingStep04Finalizable({
        ...compoundGood,
        subject: badSubject,
        refusal_class: 0n,
      }),
    ).toThrow(/Phase 8\.\.12/);
  });

  it("detects and round-trips workflow artifacts for Dir B wrong refusal class and Phase-7 compound faults", async () => {
    const malformedItem = Buffer.from("8200428109", "hex");

    // 1. Dir B wrong refusal class: accused NodeLimit over Malformed item.
    const wrongClass = await nativeDecodingFixture({
      item: malformedItem,
      reasonName: "ResolvedReferenceScriptNodeLimit",
    });
    const wrongClassDecision =
      await NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY.replay(
        wrongClass.evidence,
        wrongClass.context,
      );
    expect(wrongClassDecision.detections).toHaveLength(1);
    const wrongClassCls = await classifyCanonicalBlockViolations({
      evidence: wrongClass.evidence,
      detections: wrongClassDecision.detections,
      minimumConfirmationDepth: 1,
    });
    if (wrongClassCls.decision !== "fault_detected")
      throw new Error("expected fault_detected for wrong refusal class");
    const wrongClassArtifact =
      await prepareNativeScriptDecodingWorkflowArtifact({
        evidence: wrongClass.evidence,
        classification: wrongClassCls,
        replayContext: wrongClass.context,
      });
    const admittedWrongClass = await admitNativeScriptDecodingWorkflowArtifact(
      JSON.parse(JSON.stringify(wrongClassArtifact)),
    );
    expect(admittedWrongClass.scanReasonClass).toBe(1n);
    expect(admittedWrongClass.plan?.verdict.refusalClass).toBe(0);

    // 2. Phase-7 compound fault: Phase 12 ValueNotPreserved over Malformed item.
    const compound = await nativeDecodingFixture({
      item: malformedItem,
      rejectionReason: "ValueNotPreserved",
    });
    const compoundDecision =
      await NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY.replay(
        compound.evidence,
        compound.context,
      );
    expect(compoundDecision.detections).toHaveLength(1);
    const compoundCls = await classifyCanonicalBlockViolations({
      evidence: compound.evidence,
      detections: compoundDecision.detections,
      minimumConfirmationDepth: 1,
    });
    if (compoundCls.decision !== "fault_detected")
      throw new Error("expected fault_detected for Phase-7 compound fault");
    const compoundArtifact = await prepareNativeScriptDecodingWorkflowArtifact({
      evidence: compound.evidence,
      classification: compoundCls,
      replayContext: compound.context,
    });
    const admittedCompound = await admitNativeScriptDecodingWorkflowArtifact(
      JSON.parse(JSON.stringify(compoundArtifact)),
    );
    expect(admittedCompound.direction).toBe(1n);
    expect(admittedCompound.scanReasonClass).toBeNull();
    expect(admittedCompound.plan?.verdict.refusalClass).toBe(0);

    // 3. Phase 2 FeeBelowMinimum must NOT trigger a Phase-7 compound detection.
    const earlyPhase = await nativeDecodingFixture({
      item: malformedItem,
      rejectionReason: "FeeBelowMinimum",
    });
    expect(
      (
        await NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY.replay(
          earlyPhase.evidence,
          earlyPhase.context,
        )
      ).detections,
    ).toHaveLength(0);
  });
});
