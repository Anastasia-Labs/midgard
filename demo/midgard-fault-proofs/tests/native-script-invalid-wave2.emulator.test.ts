import {
  computeMidgardNativeTxId,
  deriveMidgardNativeTxWitnessSetCompact,
  encodeMidgardForcedTxCanonical,
  ledgerEd25519SignatureReady,
} from "@al-ft/midgard-core";
import { deriveMidgardForcedTxProofSource } from "@al-ft/midgard-core/codec/forced";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data, getAddressDetails } from "@lucid-evolution/lucid";
import { beforeAll, describe, expect, it } from "vitest";

import type { CanonicalBlockEvidence } from "../src/evidence/canonical-block-evidence.js";
import { detectNativeScriptInvalidForcedReplay } from "../src/native-script-invalid/forced.js";
import {
  admitNativeScriptInvalidForcedArtifact,
  prepareNativeScriptInvalidForcedArtifact,
} from "../src/native-script-invalid/forced-artifact.js";
import { buildNativeScriptInvalidInit } from "../src/native-script-invalid/submit-init.js";
import { buildNativeScriptInvalidStep01 } from "../src/native-script-invalid/submit-step-01.js";
import { buildNativeScriptInvalidStep01Forced } from "../src/native-script-invalid/submit-step-01-forced.js";
import { buildNativeScriptInvalidStep02 } from "../src/native-script-invalid/submit-step-02.js";
import { buildNativeScriptInvalidStep03 } from "../src/native-script-invalid/submit-step-03.js";
import { buildNativeScriptInvalidStep03StartSignerScan } from "../src/native-script-invalid/submit-step-03-staged.js";
import { buildNativeScriptInvalidStep04 } from "../src/native-script-invalid/submit-step-04.js";
import { buildNativeScriptInvalidStep05 } from "../src/native-script-invalid/submit-step-05.js";
import { admitNativeScriptInvalidWorkflowArtifact } from "../src/native-script-invalid/workflow-artifact.js";
import { parseSubmitStep01TxInclusion } from "../src/step-support.js";
import { buildCountedRoot } from "../src/transition-trace/phas.js";
import { eventKeyFingerprint } from "../src/transition-trace/reconstruct.transition-trace-reconstruction.js";
import { buildNativeScriptInvalidTransaction } from "./native-script-invalid-wrongful-rejection-lifecycle.setup.js";
import { network } from "./support/emulator/blueprints.js";
import {
  alignUnixTimeToEmulatorSlotBoundary,
  expectSingleUtxoWithUnit,
  registerChunkedVerifyRewardAccount,
} from "./support/emulator/emulator-context.js";
import { captureEmulatorSubmission } from "./support/emulator/measurement.js";
import { buildRemovalDeploymentInfo } from "./support/emulator/removal-deployment.build-removal-deployment-info.js";
import { submitSetupTx } from "./support/emulator/setup-tx.submit-setup-tx.js";
import {
  makeNativeScriptInvalidEmulatorHarness,
  publishFinalFamilyReferenceScripts,
} from "./support/final-catalogue-emulator.build-min-ada-tx-emulator-fixture.js";
import { buildNativeScriptInvalidEmulatorFixture } from "./support/final-catalogue-emulator.build-native-script-invalid-emulator-fixture.js";
import { buildInvalidForcedTransitionTraceFixture } from "./support/submit-init/forced-transitions.js";
import { setupFraudulentBlock } from "./support/submit-init/removal.js";
import {
  buildAndSubmit,
  publishProofChunks,
  submitTurns,
} from "./support/submit-steps.js";
import { syntheticDeepMembershipProof } from "./support/synthetic-deep-proof.js";

beforeAll(() => ledgerEd25519SignatureReady());

describe("native-script-invalid Wave-2 off-chain parity", () => {
  it("detects and convicts ForcedTxValid (Dir A) end-to-end on the Emulator", async () => {
    const h = await makeNativeScriptInvalidEmulatorHarness();
    const { scripts, scriptItem, witnesses, submitted, tx } =
      buildNativeScriptInvalidTransaction({
        signerCount: 1,
        falseScript: true,
      });
    const txId = computeMidgardNativeTxId(tx).toString("hex");
    const proofSource = deriveMidgardForcedTxProofSource(tx);
    const credential = getAddressDetails(
      await h.funderLucid.wallet().address(),
    ).paymentCredential!;
    const fixture = await buildInvalidForcedTransitionTraceFixture({
      operatorVkey: credential.hash,
      now:
        alignUnixTimeToEmulatorSlotBoundary(
          h.funderLucid,
          h.emulator.now() + 120_000,
        ) - 1,
    });
    const key = fixture.eventKey.ForcedTransactionEventKey.tx_order_id;
    const value: SDK.ForcedInclusionTxV1 = {
      tx_id: txId,
      submitted_source: {
        compact_cbor: proofSource.compactCbor.toString("hex"),
        witness_set_compact_cbor:
          proofSource.witnessSetCompactCbor.toString("hex"),
        field_preimage_lengths_cbor:
          proofSource.fieldPreimageLengthsCbor.toString("hex"),
      },
      verdict: "ForcedTxValid",
    };
    const keyBytes = Buffer.from(Data.to(key, SDK.OutputReference), "hex");
    const valueBytes = Buffer.from(
      Data.to(value as never, SDK.ForcedInclusionTxV1Schema as never),
      "hex",
    );
    const root = await buildCountedRoot(SDK.ROOT_DOMAINS.forcedTransactionsV1, [
      { key: keyBytes, value: valueBytes },
    ]);
    const seeded = await submitSetupTx({
      lucid: h.funderLucid,
      contracts: h.contracts,
      nonceUtxo: h.nonceUtxo,
      catalogue: h.catalogue,
      header: {
        ...fixture.header,
        forcedTransactionsRoot: root.root,
        forcedTransactionCount: root.count,
      },
    });
    const entry = {
      key,
      value,
      keyBytes,
      valueBytes,
      fullTransactionCbor: encodeMidgardForcedTxCanonical(submitted),
    };
    const eventKey = { ForcedTransactionEventKey: { tx_order_id: key } };
    const fingerprint = eventKeyFingerprint(eventKey);
    const block = {
      headerHash: seeded.headerHash,
      header: seeded.header,
      transactions: [],
      reconstruction: {
        forcedTransactions: [entry],
        rootData: { forcedTransactions: root },
        sourceEventsByFingerprint: new Map([
          [
            fingerprint,
            { phase: "ForcedTransaction", eventKey, fingerprint, entry },
          ],
        ]),
      },
    } as unknown as CanonicalBlockEvidence;

    const detections = detectNativeScriptInvalidForcedReplay(block);
    expect(detections).toHaveLength(1);
    expect(detections[0]!.evidence.subject.direction).toBe(0n);
    expect(detections[0]!.evidence.subject.source_kind).toBe(1n);
    expect(detections[0]!.evidence.subject.rejection_reason).toBeNull();

    // Honest ForcedTxValid (satisfied script) produces zero detections.
    const honest = buildNativeScriptInvalidTransaction({
      signerCount: 1,
      falseScript: false,
    });
    const honestSource = deriveMidgardForcedTxProofSource(honest.tx);
    const honestTxId = computeMidgardNativeTxId(honest.tx).toString("hex");
    expect(
      detectNativeScriptInvalidForcedReplay({
        headerHash: seeded.headerHash,
        header: seeded.header,
        reconstruction: {
          forcedTransactions: [
            {
              key,
              value: {
                tx_id: honestTxId,
                submitted_source: {
                  compact_cbor: honestSource.compactCbor.toString("hex"),
                  witness_set_compact_cbor:
                    honestSource.witnessSetCompactCbor.toString("hex"),
                  field_preimage_lengths_cbor:
                    honestSource.fieldPreimageLengthsCbor.toString("hex"),
                },
                verdict: "ForcedTxValid",
              },
              fullTransactionCbor: encodeMidgardForcedTxCanonical(
                honest.submitted,
              ),
            },
          ],
        },
      } as unknown as CanonicalBlockEvidence),
    ).toHaveLength(0);

    const artifact = await prepareNativeScriptInvalidForcedArtifact({ block });
    const reopened = await admitNativeScriptInvalidForcedArtifact(
      JSON.parse(JSON.stringify(artifact)),
    );
    const workflowArtifact = await admitNativeScriptInvalidWorkflowArtifact(
      JSON.parse(JSON.stringify(artifact)),
    );
    expect(workflowArtifact.forced?.evidence.subject.direction).toBe(0n);

    const refs = await publishFinalFamilyReferenceScripts({
      lucid: h.proverLucid,
      family: h.family,
      label: "native-script-invalid-forced-valid",
    });
    const witness = deriveMidgardNativeTxWitnessSetCompact(tx.witnessSet);
    const witnessSet = {
      addr_tx_wits_hash: witness.addrTxWitsHash.toString("hex"),
      script_tx_wits_hash: witness.scriptTxWitsHash.toString("hex"),
      redeemer_tx_wits_hash: witness.redeemerTxWitsHash.toString("hex"),
    };
    const common = {
      lucid: h.proverLucid,
      contracts: h.family,
      categoryId: h.category.categoryId,
      signer: h.proverSigner,
      nativeTxCompactCbor: proofSource.compactCbor.toString("hex"),
      witnessSet,
    };
    const init = await buildAndSubmit(buildNativeScriptInvalidInit, {
      lucid: h.proverLucid,
      blueprint: h.realBlueprint,
      deploymentInfo: buildRemovalDeploymentInfo(h.contracts, h.catalogue),
      network,
      signer: h.proverSigner,
      fraudulentBlockOutRef: seeded.fraudulentBlockOutRef,
      witnessReferenceScripts: h.witnessReferenceScripts,
    });
    const step01 = await buildAndSubmit(buildNativeScriptInvalidStep01Forced, {
      ...common,
      threadOutRef: `${init.txHash}#${init.firstStepOutputIndex.toString()}`,
      state: reopened.evidence.state,
      forcedSource: reopened.forcedSource,
      referenceScriptUtxo: refs[0]!,
    });
    const step02 = await submitTurns(buildNativeScriptInvalidStep02, {
      ...common,
      threadOutRef: step01.nextThreadOutRef,
      scriptWitnessItems: scripts,
      scriptIndex: reopened.evidence.scriptIndex,
      referenceScriptUtxo: refs[1]!,
    });
    const proof = await submitTurns(buildNativeScriptInvalidStep03, {
      ...common,
      threadOutRef: step02.nextThreadOutRef,
      scriptItemCbor: scriptItem,
      addressWitnessItems: witnesses.map((w) => w.item),
      addressWitnessVerificationKeys: witnesses.map((w) =>
        w.key.to_public().to_raw_bytes(),
      ),
      referenceScriptUtxo: refs[2]!,
      witnessReferenceScripts: h.witnessReferenceScripts,
    });
    await expectSingleUtxoWithUnit(
      h.proverLucid,
      h.family.fraudProof.spendingScriptAddress,
      proof.fraudProofUnit,
    );
  }, 300_000);

  it.each([0, 1])(
    "proves depth-64 PublishedChunkInclusion + staged <=16 signer (%i witnesses) through step 05",
    async (signerCount) => {
      const harness = await makeNativeScriptInvalidEmulatorHarness();
      const refs = await publishFinalFamilyReferenceScripts({
        lucid: harness.proverLucid,
        family: harness.family,
        label: `native-script-invalid-chunked-${signerCount.toString()}`,
      });
      const baseFixture = await buildNativeScriptInvalidEmulatorFixture({
        signerCount,
      });
      const deep = syntheticDeepMembershipProof({
        key: Buffer.from(baseFixture.prepared.badTxId, "hex"),
        value: Buffer.from(
          baseFixture.prepared.txInclusion.l2TransactionSourceCbor,
          "hex",
        ),
        branchLevels: 64,
      });
      const fixture = {
        ...baseFixture,
        transactionsRoot: deep.transactionsPhasRoot,
        prepared: {
          ...baseFixture.prepared,
          txInclusion: {
            ...baseFixture.prepared.txInclusion,
            transactionsPhasRoot: deep.transactionsPhasRoot,
            txMembershipProofCbor: deep.proofCbor,
          },
        },
      };
      harness.emulator.awaitSlot(1);
      const setup = await setupFraudulentBlock({
        funderLucid: harness.funderLucid,
        emulator: harness.emulator,
        contracts: harness.contracts,
        catalogue: harness.catalogue,
        fixture,
      });
      await registerChunkedVerifyRewardAccount(
        harness.funderLucid,
        harness.realBlueprint,
      );
      const prepared = { ...fixture.prepared, headerHash: setup.headerHash };
      const common = {
        lucid: harness.proverLucid,
        contracts: harness.family,
        categoryId: harness.category.categoryId,
        signer: harness.proverSigner,
      } as const;
      const init = await buildAndSubmit(buildNativeScriptInvalidInit, {
        lucid: harness.proverLucid,
        blueprint: harness.realBlueprint,
        deploymentInfo: buildRemovalDeploymentInfo(
          harness.contracts,
          harness.catalogue,
        ),
        network,
        signer: harness.proverSigner,
        fraudulentBlockOutRef: setup.fraudulentBlockOutRef,
        witnessReferenceScripts: harness.witnessReferenceScripts,
      });
      const published = await publishProofChunks({
        lucid: harness.proverLucid,
        signer: harness.proverSigner,
        proofCbor: deep.proofCbor,
      });
      expect(published.chunks).toHaveLength(4);
      const step01Capture = await captureEmulatorSubmission(
        harness.emulator,
        () =>
          buildAndSubmit(buildNativeScriptInvalidStep01, {
            ...common,
            blueprint: harness.realBlueprint,
            network,
            threadOutRef: `${init.txHash}#${init.firstStepOutputIndex.toString()}`,
            stateQueueBlockOutRef: setup.fraudulentBlockOutRef,
            txInclusion: parseSubmitStep01TxInclusion(prepared.txInclusion),
            publishedProofChunks: published.chunks,
            referenceScriptUtxo: refs[0],
            witnessReferenceScripts: harness.witnessReferenceScripts,
          }),
      );
      expect(step01Capture.measurement.completeSignedBytes).toBeLessThanOrEqual(
        15_872,
      );
      const step02 = await submitTurns(buildNativeScriptInvalidStep02, {
        ...common,
        threadOutRef: step01Capture.result.nextThreadOutRef,
        nativeTxCompactCbor: prepared.nativeTxCompactCbor,
        witnessSet: fixture.witnessSet,
        scriptWitnessItems: fixture.scriptWitnessItems,
        scriptIndex: prepared.scriptIndex,
        referenceScriptUtxo: refs[1],
      });
      const step03 = await submitTurns(
        buildNativeScriptInvalidStep03StartSignerScan,
        {
          ...common,
          threadOutRef: step02.nextThreadOutRef,
          nativeTxCompactCbor: prepared.nativeTxCompactCbor,
          witnessSet: fixture.witnessSet,
          addressWitnessItems: fixture.addressWitnessItems,
          referenceScriptUtxo: refs[2],
        },
      );
      const step04 = await submitTurns(buildNativeScriptInvalidStep04, {
        ...common,
        threadOutRef: step03.nextThreadOutRef,
        nativeTxCompactCbor: prepared.nativeTxCompactCbor,
        witnessSet: fixture.witnessSet,
        addressWitnessItems: fixture.addressWitnessItems,
        referenceScriptUtxo: refs[3],
      });
      expect(step04.action).toBe("FinalizeSignerScan");

      let threadOutRef = step04.nextThreadOutRef;
      let proofUnit: string | undefined;
      while (proofUnit === undefined) {
        const evalCapture = await captureEmulatorSubmission(
          harness.emulator,
          () =>
            buildAndSubmit(buildNativeScriptInvalidStep05, {
              ...common,
              threadOutRef,
              scriptIndex: prepared.scriptIndex,
              scriptItemCbor: fixture.scriptItem,
              addressWitnessItems: fixture.addressWitnessItems,
              referenceScriptUtxo: refs[4],
              witnessReferenceScripts: harness.witnessReferenceScripts,
            }),
        );
        expect(evalCapture.measurement.completeSignedBytes).toBeLessThanOrEqual(
          15_872,
        );
        if ("fraudProofUnit" in evalCapture.result) {
          proofUnit = evalCapture.result.fraudProofUnit;
        } else {
          threadOutRef = evalCapture.result.nextThreadOutRef;
        }
      }
      await expectSingleUtxoWithUnit(
        harness.proverLucid,
        harness.family.fraudProof.spendingScriptAddress,
        proofUnit,
      );
    },
    300_000,
  );
});
