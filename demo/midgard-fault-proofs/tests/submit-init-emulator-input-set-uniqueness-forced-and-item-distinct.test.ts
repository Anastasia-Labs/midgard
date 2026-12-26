/**
 * Emulator lifecycle tests for Wave-2 `input-set-uniqueness` paths:
 *
 * 1. `ForcedTxValid` (Direction A on a forced transaction): `step_01`
 *    `ForcedSource` routes to `step_02` with 2-field `[bad_tx_id, 1]` and
 *    `step_02` opens the forced compact CBOR (`source_kind = 1`) to mint the
 *    permanent fraud-proof token for both duplicate spend inputs and
 *    spend/reference overlap.
 * 2. `step_04` Arm 2 (`ItemDistinct`): O(1) finalization directly from cursor
 *    `(0, 0)` on unordered spend inputs and reversed cross-field coordinates,
 *    plus local and on-chain refusal when the accused pair is a genuine
 *    duplicate.
 */
import { Store, Trie } from "@aiken-lang/merkle-patricia-forestry";
import { encodeMidgardFieldPreimage, outRefLabel } from "@al-ft/midgard-core";
import {
  type ForcedInclusionTxV1,
  ForcedInclusionTxV1Schema,
  type MidgardTxInput,
  OutputReference,
  Proof,
  ROOT_DOMAINS,
} from "@al-ft/midgard-sdk/core";
import {
  FraudProofTokenDatum,
  InputSetUniquenessStep04FullSpendRedeemerSchema,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data, getAddressDetails } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { INPUT_SET_UNIQUENESS_CATEGORY_LABEL } from "../src/input-set-uniqueness/contracts.js";
import { requireLinearFaultThreadUtxo } from "../src/linear-fault-family.js";
import { buildLinearFaultFinalize } from "../src/linear-fault-finalize.js";
import { buildCountedRoot } from "../src/transition-trace/phas.js";
import { network } from "./support/emulator/blueprints.js";
import {
  alignUnixTimeToEmulatorSlotBoundary,
  expectSingleUtxoWithUnit,
} from "./support/emulator/emulator-context.js";
import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { submitSetupTx } from "./support/emulator/setup-tx.js";
import {
  buildInputSetUniquenessFixture,
  isuOutRef,
  makeInputSetUniquenessEmulatorHarness,
  publishInputSetUniquenessReferenceScripts,
} from "./support/input-set-uniqueness-emulator.build-input-set-uniqueness-fixture.js";
import { buildInvalidForcedTransitionTraceFixture } from "./support/submit-init/forced-transitions.js";
import {
  submitInputSetUniquenessForcedStep01,
  submitInputSetUniquenessInit,
  submitInputSetUniquenessStep02,
  submitInputSetUniquenessStep03,
  submitInputSetUniquenessStep04ItemDistinct,
} from "./support/submit-steps.input-set-uniqueness.js";
import { buildAndSubmit } from "./support/submit-steps.js";

const setupForcedScenario = async ({
  spendInputs,
  referenceInputs,
  verdict,
}: {
  readonly spendInputs: readonly MidgardTxInput[];
  readonly referenceInputs: readonly MidgardTxInput[];
  readonly verdict: ForcedInclusionTxV1["verdict"];
}) => {
  const harness = await makeInputSetUniquenessEmulatorHarness();
  const fixture = await buildInputSetUniquenessFixture({
    spendInputs,
    referenceInputs,
    validity: "TxIsInvalid",
  });
  const credential = getAddressDetails(
    await harness.funderLucid.wallet().address(),
  ).paymentCredential;
  if (credential?.type !== "Key") throw new Error("funder key is absent");
  const base = await buildInvalidForcedTransitionTraceFixture({
    operatorVkey: credential.hash,
    now:
      alignUnixTimeToEmulatorSlotBoundary(
        harness.funderLucid,
        harness.emulator.now() + 120_000,
      ) - 1,
  });
  const sourceKey = base.eventKey.ForcedTransactionEventKey.tx_order_id;
  const forcedTransaction: ForcedInclusionTxV1 = {
    tx_id: fixture.nativeTxId,
    submitted_source: fixture.forcedSource,
    verdict,
  };
  const keyBytes = Buffer.from(Data.to(sourceKey, OutputReference), "hex");
  const valueBytes = Buffer.from(
    Data.to(forcedTransaction as never, ForcedInclusionTxV1Schema as never),
    "hex",
  );
  const forcedRoot = await buildCountedRoot(ROOT_DOMAINS.forcedTransactionsV1, [
    { key: keyBytes, value: valueBytes },
  ]);
  const store = new Store(undefined);
  await store.ready();
  const trie = new Trie(store);
  await trie.insert(keyBytes, valueBytes);
  const membershipProof = await trie.prove(keyBytes);
  const membership = {
    domain: forcedRoot.domain,
    root: forcedRoot.root,
    phas_root: forcedRoot.phasRoot,
    count: forcedRoot.count,
    key: sourceKey,
    value: forcedTransaction,
    proof: Data.from(membershipProof.toCBOR().toString("hex"), Proof),
  };
  const setup = await submitSetupTx({
    lucid: harness.funderLucid,
    contracts: harness.contracts,
    nonceUtxo: harness.nonceUtxo,
    catalogue: harness.catalogue,
    header: { ...base.header, forcedTransactionsRoot: forcedRoot.root },
  });
  const references = await publishInputSetUniquenessReferenceScripts({
    lucid: harness.funderLucid,
    contracts: harness.family,
  });
  const init = await submitInputSetUniquenessInit({
    lucid: harness.proverLucid,
    blueprint: harness.realBlueprint,
    network,
    contracts: harness.family,
    category: harness.category,
    catalogue: {
      policyId: harness.contracts.fraudProofCatalogue.policyId,
      spendingScriptAddress:
        harness.contracts.fraudProofCatalogue.spendingScriptAddress,
      root: harness.catalogue.root,
    },
    signer: harness.proverSigner,
    fraudulentBlockOutRef: setup.fraudulentBlockOutRef,
    witnessReferenceScripts: harness.witnessReferenceScripts,
  });
  return {
    harness,
    fixture,
    header: setup.header,
    membership,
    references,
    init,
  };
};

describe("input-set-uniqueness ForcedTxValid and step-04 ItemDistinct emulator lifecycle", () => {
  it("convicts ForcedTxValid duplicate spend inputs via step_01 (srcKind=1) -> step_02", async () => {
    const scenario = await setupForcedScenario({
      spendInputs: [isuOutRef("11", 0), isuOutRef("22", 0), isuOutRef("11", 0)],
      referenceInputs: [isuOutRef("33", 0)],
      verdict: "ForcedTxValid",
    });
    const step01 = await submitInputSetUniquenessForcedStep01({
      lucid: scenario.harness.proverLucid,
      contracts: scenario.harness.family,
      categoryId: scenario.harness.category.categoryId,
      signer: scenario.harness.proverSigner,
      threadOutRef: scenario.init.nextThreadOutRef,
      header: scenario.header,
      membership: scenario.membership,
      referenceScriptUtxo: scenario.references[0],
    });
    expect(step01.nextStepIndex).toBe(1);
    expect(step01.stepState).toEqual({
      bad_tx_id: scenario.fixture.nativeTxId,
      source_kind: 1n,
    });

    const step02 = await submitInputSetUniquenessStep02({
      lucid: scenario.harness.proverLucid,
      contracts: scenario.harness.family,
      categoryId: scenario.harness.category.categoryId,
      signer: scenario.harness.proverSigner,
      threadOutRef: step01.nextThreadOutRef,
      claim: { kind: "duplicateSpendInputs", firstIndex: 0n, secondIndex: 2n },
      nativeTxCompactCbor: scenario.fixture.forcedSource.compact_cbor,
      spendInputItemCbors: scenario.fixture.spendInputItemCbors,
      referenceInputItemCbors: scenario.fixture.referenceInputItemCbors,
      referenceScriptUtxo: scenario.references[1],
      witnessReferenceScripts: scenario.harness.witnessReferenceScripts,
    });
    const proofUtxo = await expectSingleUtxoWithUnit(
      scenario.harness.proverLucid,
      step02.fraudProofAddress,
      step02.fraudProofUnit,
    );
    expect(outRefLabel(proofUtxo)).toBe(step02.fraudProofOutRef);
    expect(Data.from(proofUtxo.datum!, FraudProofTokenDatum)).toEqual({
      fraud_prover: scenario.harness.proverSigner.paymentKeyHash,
    });
  }, 600_000);

  it("convicts ForcedTxValid spend/reference overlap via step_01 (srcKind=1) -> step_02", async () => {
    const scenario = await setupForcedScenario({
      spendInputs: [isuOutRef("11", 0), isuOutRef("22", 0)],
      referenceInputs: [isuOutRef("33", 0), isuOutRef("22", 0)],
      verdict: "ForcedTxValid",
    });
    const step01 = await submitInputSetUniquenessForcedStep01({
      lucid: scenario.harness.proverLucid,
      contracts: scenario.harness.family,
      categoryId: scenario.harness.category.categoryId,
      signer: scenario.harness.proverSigner,
      threadOutRef: scenario.init.nextThreadOutRef,
      header: scenario.header,
      membership: scenario.membership,
      referenceScriptUtxo: scenario.references[0],
    });
    expect(step01.nextStepIndex).toBe(1);

    const step02 = await submitInputSetUniquenessStep02({
      lucid: scenario.harness.proverLucid,
      contracts: scenario.harness.family,
      categoryId: scenario.harness.category.categoryId,
      signer: scenario.harness.proverSigner,
      threadOutRef: step01.nextThreadOutRef,
      claim: {
        kind: "spendReferenceOverlap",
        spendIndex: 1n,
        referenceIndex: 1n,
      },
      nativeTxCompactCbor: scenario.fixture.forcedSource.compact_cbor,
      spendInputItemCbors: scenario.fixture.spendInputItemCbors,
      referenceInputItemCbors: scenario.fixture.referenceInputItemCbors,
      referenceScriptUtxo: scenario.references[1],
      witnessReferenceScripts: scenario.harness.witnessReferenceScripts,
    });
    await expectSingleUtxoWithUnit(
      scenario.harness.proverLucid,
      step02.fraudProofAddress,
      step02.fraudProofUnit,
    );
  }, 600_000);

  it("convicts unordered spend inputs and reversed cross-field misclassifications in O(1) via step_04 ItemDistinct", async () => {
    for (const testCase of [
      {
        spendInputs: [isuOutRef("33", 0), isuOutRef("11", 0)],
        referenceInputs: [isuOutRef("55", 0)],
        accused: {
          first_field_index: 0n,
          first_item_index: 0n,
          second_field_index: 0n,
          second_item_index: 1n,
        },
      },
      {
        spendInputs: [isuOutRef("11", 0)],
        referenceInputs: [isuOutRef("22", 0)],
        accused: {
          first_field_index: 1n,
          first_item_index: 0n,
          second_field_index: 0n,
          second_item_index: 0n,
        },
      },
    ]) {
      const scenario = await setupForcedScenario({
        spendInputs: testCase.spendInputs,
        referenceInputs: testCase.referenceInputs,
        verdict: {
          ForcedTxInvalid: { reason: { DuplicateInput: testCase.accused } },
        },
      });
      const step01 = await submitInputSetUniquenessForcedStep01({
        lucid: scenario.harness.proverLucid,
        contracts: scenario.harness.family,
        categoryId: scenario.harness.category.categoryId,
        signer: scenario.harness.proverSigner,
        threadOutRef: scenario.init.nextThreadOutRef,
        header: scenario.header,
        membership: scenario.membership,
        referenceScriptUtxo: scenario.references[0],
      });
      expect(step01.nextStepIndex).toBe(2);
      const step03 = await submitInputSetUniquenessStep03({
        lucid: scenario.harness.proverLucid,
        contracts: scenario.harness.family,
        categoryId: scenario.harness.category.categoryId,
        signer: scenario.harness.proverSigner,
        threadOutRef: step01.nextThreadOutRef,
        nativeTxCompactCbor: scenario.fixture.forcedSource.compact_cbor,
        spendInputItemCbors: scenario.fixture.spendInputItemCbors,
        referenceInputItemCbors: scenario.fixture.referenceInputItemCbors,
        referenceScriptUtxo: scenario.references[2],
      });
      const finalized = await submitInputSetUniquenessStep04ItemDistinct({
        lucid: scenario.harness.proverLucid,
        contracts: scenario.harness.family,
        categoryId: scenario.harness.category.categoryId,
        signer: scenario.harness.proverSigner,
        threadOutRef: step03.nextThreadOutRef,
        nativeTxCompactCbor: scenario.fixture.forcedSource.compact_cbor,
        spendInputItemCbors: scenario.fixture.spendInputItemCbors,
        referenceInputItemCbors: scenario.fixture.referenceInputItemCbors,
        referenceScriptUtxo: scenario.references[3],
        witnessReferenceScripts: scenario.harness.witnessReferenceScripts,
      });
      await expectSingleUtxoWithUnit(
        scenario.harness.proverLucid,
        scenario.harness.family.fraudProof.spendingScriptAddress,
        finalized.fraudProofUnit,
      );
    }
  }, 600_000);

  it("refuses step_04 ItemDistinct locally and on-chain when the accused pair is a genuine duplicate", async () => {
    const scenario = await setupForcedScenario({
      spendInputs: [isuOutRef("11", 0), isuOutRef("22", 0)],
      referenceInputs: [isuOutRef("22", 0)],
      verdict: {
        ForcedTxInvalid: {
          reason: {
            DuplicateInput: {
              first_field_index: 0n,
              first_item_index: 1n,
              second_field_index: 1n,
              second_item_index: 0n,
            },
          },
        },
      },
    });
    const step01 = await submitInputSetUniquenessForcedStep01({
      lucid: scenario.harness.proverLucid,
      contracts: scenario.harness.family,
      categoryId: scenario.harness.category.categoryId,
      signer: scenario.harness.proverSigner,
      threadOutRef: scenario.init.nextThreadOutRef,
      header: scenario.header,
      membership: scenario.membership,
      referenceScriptUtxo: scenario.references[0],
    });
    const step03 = await submitInputSetUniquenessStep03({
      lucid: scenario.harness.proverLucid,
      contracts: scenario.harness.family,
      categoryId: scenario.harness.category.categoryId,
      signer: scenario.harness.proverSigner,
      threadOutRef: step01.nextThreadOutRef,
      nativeTxCompactCbor: scenario.fixture.forcedSource.compact_cbor,
      spendInputItemCbors: scenario.fixture.spendInputItemCbors,
      referenceInputItemCbors: scenario.fixture.referenceInputItemCbors,
      referenceScriptUtxo: scenario.references[2],
    });
    await expect(
      submitInputSetUniquenessStep04ItemDistinct({
        lucid: scenario.harness.proverLucid,
        contracts: scenario.harness.family,
        categoryId: scenario.harness.category.categoryId,
        signer: scenario.harness.proverSigner,
        threadOutRef: step03.nextThreadOutRef,
        nativeTxCompactCbor: scenario.fixture.forcedSource.compact_cbor,
        spendInputItemCbors: scenario.fixture.spendInputItemCbors,
        referenceInputItemCbors: scenario.fixture.referenceInputItemCbors,
        referenceScriptUtxo: scenario.references[3],
        witnessReferenceScripts: scenario.harness.witnessReferenceScripts,
      }),
    ).rejects.toThrow(/not distinct in-range items/u);

    const spendPreimage = encodeMidgardFieldPreimage(
      scenario.fixture.spendInputItemCbors.map((hex) =>
        Buffer.from(hex, "hex"),
      ),
    ).toString("hex");
    const refPreimage = encodeMidgardFieldPreimage(
      scenario.fixture.referenceInputItemCbors.map((hex) =>
        Buffer.from(hex, "hex"),
      ),
    ).toString("hex");
    const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
      family: INPUT_SET_UNIQUENESS_CATEGORY_LABEL,
      lucid: scenario.harness.proverLucid,
      contracts: scenario.harness.family,
      categoryId: scenario.harness.category.categoryId,
      stepIndex: 3,
      threadOutRef: step03.nextThreadOutRef,
    });
    await expectOnchainRefusal(
      () =>
        buildAndSubmit(buildLinearFaultFinalize, {
          lucid: scenario.harness.proverLucid,
          family: "input-set-uniqueness",
          stepIndex: 3,
          step: scenario.harness.family.steps[3],
          computationThread: scenario.harness.family.computationThread,
          fraudProof: scenario.harness.family.fraudProof,
          signer: scenario.harness.proverSigner,
          threadUtxo,
          threadToken,
          spendRedeemerSchema: InputSetUniquenessStep04FullSpendRedeemerSchema,
          buildFamilyArgs: ({
            inputIndex,
            outputIndex,
            fraudProofMintRedeemerIndex,
          }) => ({
            ItemDistinct: {
              input_index: inputIndex,
              output_index: outputIndex,
              fraud_proof_mint_redeemer_index: fraudProofMintRedeemerIndex,
              native_tx_compact_cbor:
                scenario.fixture.forcedSource.compact_cbor,
              field1_carriage: { Inline: { preimage: spendPreimage } },
              field2_carriage: { Inline: { preimage: refPreimage } },
            },
          }),
          referenceScriptUtxo: scenario.references[3],
          witnessReferenceScripts: scenario.harness.witnessReferenceScripts,
        }),
      {
        refusedBy: "fraud_proofs/input_set_uniqueness/step_04",
        check: /^Validator returned false$/u,
      },
    );
  }, 600_000);
});
