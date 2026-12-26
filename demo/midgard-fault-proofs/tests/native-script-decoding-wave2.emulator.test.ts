import * as SDK from "@al-ft/midgard-sdk/core";
import {
  isNativeScriptDecodingCompoundScanState,
  NATIVE_SCRIPT_DECODING_CLASS_PENDING,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data, toUnit } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { buildNativeScriptDecodingStep02Evidence } from "../src/native-script-decoding/evidence.js";
import {
  type NativeScriptDecodingFinding,
  NativeScriptDecodingProvability,
} from "../src/native-script-decoding/finding.js";
import { buildNativeScriptDecodingScanPlan } from "../src/native-script-decoding/scan-plan.build-native-script-decoding-scan-plan.js";
import { NativeScriptDecodingPlanRoutes } from "../src/native-script-decoding/scan-plan.native-script-decoding-plan-costs.js";
import { network } from "./support/emulator/blueprints.js";
import { expectSingleUtxoWithUnit } from "./support/emulator/emulator-context.js";
import {
  decodingCanonicalItem,
  decodingMalformedMultiChunkItem,
} from "./support/native-script-decoding-emulator.build-decoding-ledger-fixture.js";
import {
  decodingProverDeps,
  type DecodingScenario,
  makeDecodingEmulatorHarness,
  publishDecodingReferenceScripts,
  setupDecodingScenario,
} from "./support/native-script-decoding-emulator.setup-decoding-scenario.js";
import { proveNativeScriptDecodingFault } from "./support/native-script-decoding-prover.prove-native-script-decoding-fault.js";
import { publishProofChunks } from "./support/submit-steps.js";
import {
  submitNativeScriptDecodingInit,
  submitNativeScriptDecodingStep01BindNormal,
  submitNativeScriptDecodingStep01RecordForced,
  submitNativeScriptDecodingStep02,
} from "./support/submit-steps.native-script-decoding.js";

const FORCED_ORDER_KEY: SDK.OutputReference = {
  transactionId: "cd".repeat(32),
  outputIndex: 0n,
};

const NODE_LIMIT_VERDICT: SDK.OperatorVerdict = {
  ForcedTxInvalid: {
    reason: {
      ResolvedReferenceScriptNodeLimit: { source_kind: 1n, input_index: 0n },
    },
  },
};

const VALUE_NOT_PRESERVED_VERDICT: SDK.OperatorVerdict = {
  ForcedTxInvalid: { reason: "ValueNotPreserved" },
};

type DecodingHarness = Awaited<ReturnType<typeof makeDecodingEmulatorHarness>>;
type DecodingRefs = Awaited<ReturnType<typeof publishDecodingReferenceScripts>>;

const stepRefsOf = (refs: DecodingRefs) => ({
  step01: refs[0],
  step02: refs[1],
  step03OpenSubject: refs[2],
  step03BindDescriptor: refs[3],
  step03AdvanceOrClose: refs[4],
  step04: refs[5],
});

const initDecodingThread = (
  harness: DecodingHarness,
  fraudulentBlockOutRef: string,
) =>
  submitNativeScriptDecodingInit({
    lucid: harness.proverLucid,
    blueprint: harness.realBlueprint,
    network,
    contracts: harness.decoding,
    category: harness.category,
    catalogue: {
      policyId: harness.contracts.fraudProofCatalogue.policyId,
      spendingScriptAddress:
        harness.contracts.fraudProofCatalogue.spendingScriptAddress,
      root: harness.catalogue.root,
    },
    signer: harness.proverSigner,
    fraudulentBlockOutRef,
    witnessReferenceScripts: harness.witnessReferenceScripts,
  });

const expectProvenAndBurned = async (
  harness: DecodingHarness,
  scenario: DecodingScenario,
  fraudProofUnit: string,
) => {
  const { proverLucid, decoding, category } = harness;
  const threadUnit = toUnit(
    decoding.computationThread.policyId,
    `${category.categoryId}${scenario.setup.headerHash}`,
  );
  for (const step of decoding.steps) {
    await expect(
      proverLucid.utxosAtWithUnit(step.spendingScriptAddress, threadUnit),
    ).resolves.toHaveLength(0);
  }
  const utxo = await expectSingleUtxoWithUnit(
    proverLucid,
    decoding.fraudProof.spendingScriptAddress,
    fraudProofUnit,
  );
  expect(utxo.assets[fraudProofUnit]).toBe(1n);
};

describe("native-script-decoding Wave-2 emulator lifecycles", () => {
  it("runs step-02 Arms 1-3 self-loop with PublishedChunkMembership (forced) and phas (accepted)", async () => {
    // A. Forced thread: Arm 1 OpenForced -> Arm 2 StageEvent (chunked) -> Arm 3 FinishStep (chunked) -> prover finishes.
    const harness = await makeDecodingEmulatorHarness();
    const item = decodingCanonicalItem();
    const scenario = await setupDecodingScenario({
      harness,
      referenceScriptItemBytes: item,
      source: { kind: "forced", verdict: NODE_LIMIT_VERDICT },
      decoyTransactionCount: 2,
    });
    const refs = await publishDecodingReferenceScripts({
      lucid: harness.funderLucid,
      contracts: harness.decoding,
    });
    const init = await initDecodingThread(
      harness,
      scenario.setup.fraudulentBlockOutRef,
    );
    const step01 = await submitNativeScriptDecodingStep01RecordForced({
      lucid: harness.proverLucid,
      contracts: harness.decoding,
      categoryId: harness.category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: init.nextThreadOutRef,
      referenceScriptUtxo: refs[0],
    });
    const step02Ev = await buildNativeScriptDecodingStep02Evidence({
      reconstruction: scenario.block.reconstruction,
      eventKey: {
        ForcedTransactionEventKey: { tx_order_id: FORCED_ORDER_KEY },
      },
    });
    const step02Common = {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: harness.decoding,
      categoryId: harness.category.categoryId,
      signer: harness.proverSigner,
      reconstruction: scenario.block.reconstruction,
      forcedOrderKey: FORCED_ORDER_KEY,
      referenceScriptUtxo: refs[1],
      witnessReferenceScripts: harness.witnessReferenceScripts,
    };

    const arm1 = await submitNativeScriptDecodingStep02({
      ...step02Common,
      threadOutRef: step01.nextThreadOutRef,
      staged: true,
    });
    expect(arm1.nextStage).toBe("step02");

    const evChunks = await publishProofChunks({
      lucid: harness.proverLucid,
      signer: harness.proverSigner,
      proofCbor: Data.to(step02Ev.eventToStepMembership.proof, SDK.Proof),
    });
    const arm2 = await submitNativeScriptDecodingStep02({
      ...step02Common,
      threadOutRef: arm1.nextThreadOutRef,
      publishedProofChunks: evChunks.chunks,
    });
    expect(arm2.nextStage).toBe("step02");

    const stepChunks = await publishProofChunks({
      lucid: harness.proverLucid,
      signer: harness.proverSigner,
      proofCbor: Data.to(step02Ev.transitionStepMembership.proof, SDK.Proof),
    });
    const arm3 = await submitNativeScriptDecodingStep02({
      ...step02Common,
      threadOutRef: arm2.nextThreadOutRef,
      publishedProofChunks: stepChunks.chunks,
    });
    expect(arm3.nextStage).toBe("openSubject");

    // Resume from step-03-open-subject through step-04 via prover.
    const plan = buildNativeScriptDecodingScanPlan({
      itemBytes: item,
      direction: 1,
      scanReasonClass: 1n,
    });
    const finding: NativeScriptDecodingFinding = {
      direction: 1n,
      sourceKind: 1n,
      event: {
        kind: "forcedEvent",
        orderKeyCbor: Data.to(FORCED_ORDER_KEY, SDK.OutputReference),
      },
      headerHash: scenario.setup.headerHash,
      fraudulentBlockOutRef: scenario.setup.fraudulentBlockOutRef,
      accusedOutpointSourceKind: 1n,
      accusedOutpointCursor: 0n,
      scanReasonClass: 1n,
      provability: NativeScriptDecodingProvability.MachineRoute,
      descriptor: {
        referenceScriptLanguage: 0,
        outputIndex: 0,
        totalLength: item.length,
      },
      estimatedThreadTxCount: 6 + plan.segments.length,
    };
    const outcome = await Effect.runPromise(
      proveNativeScriptDecodingFault(
        finding,
        decodingProverDeps({
          harness,
          scenario,
          referenceScriptItemBytes: item,
          referenceScriptUtxos: stepRefsOf(refs),
        }),
      ),
    );
    if (outcome.kind !== "proven")
      throw new Error(`expected proven, got ${JSON.stringify(outcome)}`);
    await expectProvenAndBurned(harness, scenario, outcome.fraudProofUnit);

    // B. Accepted thread: BoundAccepted -> Arm 2 StageEvent (phas) -> Arm 3 FinishStep (phas).
    const h2 = await makeDecodingEmulatorHarness();
    const badItem = decodingMalformedMultiChunkItem();
    const s2 = await setupDecodingScenario({
      harness: h2,
      referenceScriptItemBytes: badItem,
      source: { kind: "normal" },
      decoyTransactionCount: 2,
    });
    const refs2 = await publishDecodingReferenceScripts({
      lucid: h2.funderLucid,
      contracts: h2.decoding,
    });
    const init2 = await initDecodingThread(h2, s2.setup.fraudulentBlockOutRef);
    const s2Step01 = await submitNativeScriptDecodingStep01BindNormal({
      lucid: h2.proverLucid,
      blueprint: h2.realBlueprint,
      network,
      contracts: h2.decoding,
      categoryId: h2.category.categoryId,
      signer: h2.proverSigner,
      threadOutRef: init2.nextThreadOutRef,
      stateQueueBlockOutRef: s2.setup.fraudulentBlockOutRef,
      txInclusion: s2.block.txInclusion!,
      referenceScriptUtxo: refs2[0],
      witnessReferenceScripts: h2.witnessReferenceScripts,
    });
    const accArm2 = await submitNativeScriptDecodingStep02({
      lucid: h2.proverLucid,
      blueprint: h2.realBlueprint,
      network,
      contracts: h2.decoding,
      categoryId: h2.category.categoryId,
      signer: h2.proverSigner,
      threadOutRef: s2Step01.nextThreadOutRef,
      reconstruction: s2.block.reconstruction,
      chosenOutpoint: { sourceKind: s2.accusedSourceKind, cursor: 0n },
      staged: true,
      referenceScriptUtxo: refs2[1],
      witnessReferenceScripts: h2.witnessReferenceScripts,
    });
    expect(accArm2.nextStage).toBe("step02");
    const accArm3 = await submitNativeScriptDecodingStep02({
      lucid: h2.proverLucid,
      blueprint: h2.realBlueprint,
      network,
      contracts: h2.decoding,
      categoryId: h2.category.categoryId,
      signer: h2.proverSigner,
      threadOutRef: accArm2.nextThreadOutRef,
      reconstruction: s2.block.reconstruction,
      chosenOutpoint: { sourceKind: s2.accusedSourceKind, cursor: 0n },
      referenceScriptUtxo: refs2[1],
      witnessReferenceScripts: h2.witnessReferenceScripts,
    });
    expect(accArm3.nextStage).toBe("openSubject");
  }, 600_000);

  it("proves Dir B wrong refusal class via PMachineBindMalformed at step-03 bind-descriptor", async () => {
    const harness = await makeDecodingEmulatorHarness();
    const emptyTag0 = Buffer.from("820040", "hex");
    const scenario = await setupDecodingScenario({
      harness,
      referenceScriptItemBytes: emptyTag0,
      source: { kind: "forced", verdict: NODE_LIMIT_VERDICT },
    });
    const plan = buildNativeScriptDecodingScanPlan({
      itemBytes: emptyTag0,
      direction: 1,
      scanReasonClass: 1n,
    });
    expect(plan.route).toBe(NativeScriptDecodingPlanRoutes.BindMalformed);

    const refs = await publishDecodingReferenceScripts({
      lucid: harness.funderLucid,
      contracts: harness.decoding,
    });
    const finding: NativeScriptDecodingFinding = {
      direction: 1n,
      sourceKind: 1n,
      event: {
        kind: "forcedEvent",
        orderKeyCbor: Data.to(FORCED_ORDER_KEY, SDK.OutputReference),
      },
      headerHash: scenario.setup.headerHash,
      fraudulentBlockOutRef: scenario.setup.fraudulentBlockOutRef,
      accusedOutpointSourceKind: 1n,
      accusedOutpointCursor: 0n,
      scanReasonClass: 1n,
      provability: NativeScriptDecodingProvability.MachineRoute,
      descriptor: {
        referenceScriptLanguage: 0,
        outputIndex: 0,
        totalLength: emptyTag0.length,
      },
      estimatedThreadTxCount: 6,
    };
    const outcome = await Effect.runPromise(
      proveNativeScriptDecodingFault(
        finding,
        decodingProverDeps({
          harness,
          scenario,
          referenceScriptItemBytes: emptyTag0,
          referenceScriptUtxos: stepRefsOf(refs),
        }),
      ),
    );
    if (outcome.kind !== "proven")
      throw new Error(`expected proven, got ${JSON.stringify(outcome)}`);
    expect(outcome.txHashes).toHaveLength(6);
    await expectProvenAndBurned(harness, scenario, outcome.fraudProofUnit);
  }, 600_000);

  it("proves Dir B wrong refusal class via PScanRefused at step-03 advance-or-close", async () => {
    const harness = await makeDecodingEmulatorHarness();
    const item = decodingMalformedMultiChunkItem();
    const scenario = await setupDecodingScenario({
      harness,
      referenceScriptItemBytes: item,
      source: { kind: "forced", verdict: NODE_LIMIT_VERDICT },
    });
    const plan = buildNativeScriptDecodingScanPlan({
      itemBytes: item,
      direction: 1,
      scanReasonClass: 1n,
    });
    expect(plan.route).toBe(NativeScriptDecodingPlanRoutes.Machine);
    expect(plan.verdict.refusalClass).toBe(0);

    const refs = await publishDecodingReferenceScripts({
      lucid: harness.funderLucid,
      contracts: harness.decoding,
    });
    const finding: NativeScriptDecodingFinding = {
      direction: 1n,
      sourceKind: 1n,
      event: {
        kind: "forcedEvent",
        orderKeyCbor: Data.to(FORCED_ORDER_KEY, SDK.OutputReference),
      },
      headerHash: scenario.setup.headerHash,
      fraudulentBlockOutRef: scenario.setup.fraudulentBlockOutRef,
      accusedOutpointSourceKind: 1n,
      accusedOutpointCursor: 0n,
      scanReasonClass: 1n,
      provability: NativeScriptDecodingProvability.MachineRoute,
      descriptor: {
        referenceScriptLanguage: 0,
        outputIndex: 0,
        totalLength: item.length,
      },
      estimatedThreadTxCount: 7 + plan.segments.length,
    };
    const outcome = await Effect.runPromise(
      proveNativeScriptDecodingFault(
        finding,
        decodingProverDeps({
          harness,
          scenario,
          referenceScriptItemBytes: item,
          referenceScriptUtxos: stepRefsOf(refs),
        }),
      ),
    );
    if (outcome.kind !== "proven")
      throw new Error(`expected proven, got ${JSON.stringify(outcome)}`);
    expect(outcome.txHashes).toHaveLength(7 + plan.segments.length);
    await expectProvenAndBurned(harness, scenario, outcome.fraudProofUnit);
  }, 600_000);

  it("proves a Phase-7 compound fault (17-field Constr 0) over a Phase-12 ValueNotPreserved forced rejection", async () => {
    const harness = await makeDecodingEmulatorHarness();
    const item = decodingMalformedMultiChunkItem();
    const scenario = await setupDecodingScenario({
      harness,
      referenceScriptItemBytes: item,
      source: { kind: "forced", verdict: VALUE_NOT_PRESERVED_VERDICT },
    });
    const plan = buildNativeScriptDecodingScanPlan({
      itemBytes: item,
      direction: 1,
      scanReasonClass: null,
    });
    expect(plan.route).toBe(NativeScriptDecodingPlanRoutes.Machine);
    expect(plan.verdict.refusalClass).toBe(0);

    const refs = await publishDecodingReferenceScripts({
      lucid: harness.funderLucid,
      contracts: harness.decoding,
    });
    const init = await initDecodingThread(
      harness,
      scenario.setup.fraudulentBlockOutRef,
    );
    const step01 = await submitNativeScriptDecodingStep01RecordForced({
      lucid: harness.proverLucid,
      contracts: harness.decoding,
      categoryId: harness.category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: init.nextThreadOutRef,
      referenceScriptUtxo: refs[0],
    });
    const step02 = await submitNativeScriptDecodingStep02({
      lucid: harness.proverLucid,
      contracts: harness.decoding,
      categoryId: harness.category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: step01.nextThreadOutRef,
      reconstruction: scenario.block.reconstruction,
      forcedOrderKey: FORCED_ORDER_KEY,
      chosenOutpoint: { sourceKind: 1n, cursor: 0n },
      referenceScriptUtxo: refs[1],
    });
    expect(step02.scanState.scan_reason_class).toBe(
      NATIVE_SCRIPT_DECODING_CLASS_PENDING,
    );
    expect(isNativeScriptDecodingCompoundScanState(step02.scanState)).toBe(
      true,
    );

    const finding: NativeScriptDecodingFinding = {
      direction: 1n,
      sourceKind: 1n,
      event: {
        kind: "forcedEvent",
        orderKeyCbor: Data.to(FORCED_ORDER_KEY, SDK.OutputReference),
      },
      headerHash: scenario.setup.headerHash,
      fraudulentBlockOutRef: scenario.setup.fraudulentBlockOutRef,
      accusedOutpointSourceKind: 1n,
      accusedOutpointCursor: 0n,
      scanReasonClass: null,
      compoundFault: true,
      provability: NativeScriptDecodingProvability.MachineRoute,
      descriptor: {
        referenceScriptLanguage: 0,
        outputIndex: 0,
        totalLength: item.length,
      },
      estimatedThreadTxCount: 7 + plan.segments.length,
    };
    const outcome = await Effect.runPromise(
      proveNativeScriptDecodingFault(
        finding,
        decodingProverDeps({
          harness,
          scenario,
          referenceScriptItemBytes: item,
          referenceScriptUtxos: stepRefsOf(refs),
        }),
      ),
    );
    if (outcome.kind !== "proven")
      throw new Error(`expected proven, got ${JSON.stringify(outcome)}`);
    await expectProvenAndBurned(harness, scenario, outcome.fraudProofUnit);
  }, 600_000);
});
