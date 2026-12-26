/** Honest-commitment polarity: local gates plus raw on-chain fold refusal. */
import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { beforeAll, describe, expect, it } from "vitest";

import { buildMissingSignatureInit } from "../src/missing-signature/submit-missing-signature-init.js";
import { buildMissingSignatureStep01 } from "../src/missing-signature/submit-missing-signature-step-01.js";
import { buildMissingSignatureStep02 } from "../src/missing-signature/submit-missing-signature-step-02.js";
import { buildMissingSignatureStep04 } from "../src/missing-signature/submit-missing-signature-step-04.submit-missing-signature-step04.js";
import { network } from "./support/emulator/blueprints.js";
import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import {
  makeMissingSignatureEmulatorHarness,
  publishMissingSignatureReferenceScripts,
  setupMissingSignatureScenario,
} from "./support/missing-signature-emulator.build-missing-signature-subject.js";
import { submitRawMissingSignatureStep04 } from "./support/missing-signature-emulator.submit-raw-missing-signature-step04.js";
import { buildAndSubmit, submitTurns } from "./support/submit-steps.js";

beforeAll(() => ledgerEd25519SignatureReady());

describe("missing-signature adversarial emulator polarity", () => {
  it("refuses every honest-path local forgery and rejects the guard-bypassing conviction at step-04 on-chain", async () => {
    const harness = await makeMissingSignatureEmulatorHarness({
      useScalusEvaluator: false,
    });
    const scenario = await setupMissingSignatureScenario({
      harness,
      honest: true,
    });
    if (scenario.block.txInclusion === null)
      throw new Error("missing inclusion");
    const [step01Ref, step02Ref, step04Ref] =
      await publishMissingSignatureReferenceScripts({
        lucid: harness.funderLucid,
        contracts: harness.missingSignature,
      });
    const init = await buildAndSubmit(buildMissingSignatureInit, {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: harness.missingSignature,
      category: harness.category,
      catalogue: {
        policyId: harness.contracts.fraudProofCatalogue.policyId,
        spendingScriptAddress:
          harness.contracts.fraudProofCatalogue.spendingScriptAddress,
        root: harness.catalogue.root,
      },
      signer: harness.proverSigner,
      fraudulentBlockOutRef: scenario.setup.fraudulentBlockOutRef,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
    const one = await buildAndSubmit(buildMissingSignatureStep01, {
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: harness.missingSignature,
      categoryId: harness.category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: init.nextThreadOutRef,
      stateQueueBlockOutRef: scenario.setup.fraudulentBlockOutRef,
      txInclusion: scenario.block.txInclusion,
      referenceScriptUtxo: step01Ref,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });

    await expect(
      submitTurns(buildMissingSignatureStep02, {
        lucid: harness.proverLucid,
        contracts: harness.missingSignature,
        categoryId: harness.category.categoryId,
        signer: harness.proverSigner,
        threadOutRef: one.nextThreadOutRef,
        requiredSignerHashes: scenario.subject.requiredSignerHashes,
        nativeTxCompactCbor: scenario.block.nativeTxCompactCbor,
        badRequiredSignerHashIndex: 1n,
        referenceScriptUtxo: step02Ref,
      }),
    ).rejects.toThrow(/outside the 1-item/u);
    await expect(
      submitTurns(buildMissingSignatureStep02, {
        lucid: harness.proverLucid,
        contracts: harness.missingSignature,
        categoryId: harness.category.categoryId,
        signer: harness.proverSigner,
        threadOutRef: one.nextThreadOutRef,
        requiredSignerHashes: ["aa".repeat(28)],
        nativeTxCompactCbor: scenario.block.nativeTxCompactCbor,
        badRequiredSignerHashIndex: 0n,
        referenceScriptUtxo: step02Ref,
      }),
    ).rejects.toThrow(/not the .* commits|not the disputed transaction/u);

    const two = await submitTurns(buildMissingSignatureStep02, {
      lucid: harness.proverLucid,
      contracts: harness.missingSignature,
      categoryId: harness.category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: one.nextThreadOutRef,
      requiredSignerHashes: scenario.subject.requiredSignerHashes,
      nativeTxCompactCbor: scenario.block.nativeTxCompactCbor,
      badRequiredSignerHashIndex: 0n,
      referenceScriptUtxo: step02Ref,
    });

    // Plane one: the honest builder refuses before paying.
    await expect(
      submitTurns(buildMissingSignatureStep04, {
        lucid: harness.proverLucid,
        contracts: harness.missingSignature,
        categoryId: harness.category.categoryId,
        signer: harness.proverSigner,
        threadOutRef: two.nextThreadOutRef,
        addrTxWits: scenario.subject.addrTxWits,
        nativeTxCompactCbor: scenario.block.nativeTxCompactCbor,
        witnessSetCompact: scenario.subject.witnessSetCompact,
        referenceScriptUtxo: step04Ref,
        witnessReferenceScripts: harness.witnessReferenceScripts,
      }),
    ).rejects.toThrow(/valid witness for the accused signer hash/u);

    // Plane two: a patched prover that bypasses that guard reaches step-04's
    // Ed25519 absence fold on-chain and is refused.
    await expect(
      expectOnchainRefusal(() =>
        submitRawMissingSignatureStep04({
          harness,
          threadOutRef: two.nextThreadOutRef,
          scenario,
          referenceScriptUtxo: step04Ref,
        }),
      ),
    ).resolves.toMatch(/failed script execution/u);
  }, 600_000);
});
