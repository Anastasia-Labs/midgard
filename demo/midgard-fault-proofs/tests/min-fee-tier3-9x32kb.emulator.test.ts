/**
 * Real Lucid Evolution Emulator tests for `min_fee` worst-case field carriage:
 *
 * 1. All nine committed Midgard transaction fields (0..8) simultaneously at
 *    ~32 KB (32,757..32,768 B, Tier-3 Certified) using O(1) certificate-only
 *    carriages (`chunk_ref_input_indices: []`, zero chunk reference inputs),
 *    verifying L1 tx size < 16,384 B and full fraud-proof conviction.
 * 2. Normal-transaction aggregate Tier-1 inline overflow auto-promotion:
 *    multiple fields that individually fit Tier 1 (<= 14,336 B) but together
 *    exceed the aggregate 6,000 B inline budget are auto-promoted to Tier 2
 *    (`RawUtxo`) instead of overflowing Cardano's 16,384 B maxTxSize.
 */
import {
  encodeCbor,
  encodeMidgardFieldPreimage,
  encodeMidgardNativeTxWitnessSetCompact,
  MIDGARD_CHUNK_BYTES_K,
  MIDGARD_MAX_TIER1_REDEEMER_PREIMAGE_BYTES,
  MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES,
  outRefLabel,
} from "@al-ft/midgard-core";
import { encodeMidgardMintPolicyItem } from "@al-ft/midgard-core/codec";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { Data, type UTxO } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { planFaultProofFieldOpening } from "../src/field-opening.plan-fault-proof-field-opening.js";
import { MIN_FEE_MAX_AGGREGATE_INLINE_PREIMAGE_BYTES } from "../src/min-fee/field-planning.js";
import { prepareMinFeeFromTransactions } from "../src/prepare-min-fee.js";
import {
  VAN_ROSSEM_MAX_CPU_UNITS,
  VAN_ROSSEM_MAX_MEMORY_UNITS,
} from "../src/proof-fit/van-rossem.js";
import { parseSubmitStep01TxInclusion } from "../src/step-support.js";
import {
  buildMinFeeStep02,
  type MinFeeFieldItemCbors,
} from "../src/submit-min-fee-step-02.js";
import {
  buildCanonicalBlockFixture,
  buildFixtureTransaction,
  type FixtureTransactionInput,
  outRefCbor,
} from "./helpers/canonical-block-evidence-fixture.js";
import {
  advanceStep01,
  initThread,
  makeHarness,
} from "./submit-init-emulator-min-fee.setup-scenario.js";
import { network } from "./support/emulator/blueprints.js";
import {
  alignUnixTimeToEmulatorSlotBoundary,
  expectSingleUtxoWithUnit,
  funderPaymentKeyHash,
} from "./support/emulator/emulator-context.js";
import { makeHeader } from "./support/emulator/header-fixtures.js";
import { captureEmulatorSubmission } from "./support/emulator/measurement.js";
import { publishPlainReferenceScriptUtxo } from "./support/emulator/reference-scripts.publish-operator-lifecycle-reference-scripts.js";
import { submitSetupTx } from "./support/emulator/setup-tx.submit-setup-tx.js";
import {
  certifyFieldCarriage,
  publishFieldCarriage,
  submitTurns,
} from "./support/submit-steps.js";

const L1_MAX_TX_BYTES = 16_384;
const RESERVED_MEMORY = (VAN_ROSSEM_MAX_MEMORY_UNITS * 4n) / 5n;
const RESERVED_CPU = (VAN_ROSSEM_MAX_CPU_UNITS * 4n) / 5n;

const ascendingHash = (prefixByte: number, length: number, index: number) => {
  const bytes = Buffer.alloc(length, 0);
  bytes[0] = prefixByte;
  bytes[1] = (index >> 8) & 0xff;
  bytes[2] = index & 0xff;
  return bytes;
};

/** One canonical Midgard output padded via an indefinite Plutus Data datum to exact length. */
const largeOutputCbor = (datumPayloadBytes: number, seed: number): Buffer => {
  const datum = Buffer.concat([
    Buffer.from([0x9f]),
    Buffer.alloc(datumPayloadBytes, 0x00),
    Buffer.from([0xff]),
  ]);
  const datumHeader = Buffer.alloc(4);
  datumHeader[0] = 0x02;
  datumHeader[1] = 0x59;
  datumHeader.writeUInt16BE(datum.length, 2);
  return Buffer.concat([
    Buffer.from([0xa3, 0x00, 0x58, 0x1d, 0x60]),
    Buffer.alloc(28, seed & 0xff),
    Buffer.from([0x01, 0x82, 0x1a, 0x00, 0x4c, 0x4b, 0x40, 0xa0]),
    datumHeader,
    datum,
  ]);
};

/** One versioned PlutusV3 script wrapper `[2, bstr(payloadBytes)]`. */
const largeScriptWitnessCbor = (payloadBytes: number, fill: number): Buffer => {
  const header = Buffer.alloc(5);
  header[0] = 0x82;
  header[1] = 0x02;
  header[2] = 0x59;
  header.writeUInt16BE(payloadBytes, 3);
  return Buffer.concat([header, Buffer.alloc(payloadBytes, fill & 0xff)]);
};

/** One canonical redeemer tuple `[0, 0, bstr(payloadBytes), [1, 1]]`. */
const largeRedeemerCbor = (payloadBytes: number, fill: number): Buffer =>
  encodeCbor([0n, 0n, Buffer.alloc(payloadBytes, fill & 0xff), [1n, 1n]]);

const fieldItemCborsFromHex = (
  fields: readonly (readonly string[])[],
): MinFeeFieldItemCbors =>
  fields.map((items) =>
    items.map((item) => Buffer.from(item, "hex")),
  ) as unknown as MinFeeFieldItemCbors;

const setupFullFieldScenario = async ({
  harness,
  txInput,
  minFeeA,
  minFeeB,
}: {
  readonly harness: Awaited<ReturnType<typeof makeHarness>>;
  readonly txInput: FixtureTransactionInput;
  readonly minFeeA: bigint;
  readonly minFeeB: bigint;
}) => {
  const tx = buildFixtureTransaction(txInput);
  const block = await buildCanonicalBlockFixture({ transactions: [tx] });
  const operatorVkey = await funderPaymentKeyHash(harness.funderLucid);
  const start =
    alignUnixTimeToEmulatorSlotBoundary(
      harness.funderLucid,
      harness.emulator.now() + 120_000,
    ) - 1;
  const header: SDK.Header = {
    ...makeHeader(operatorVkey, start, block.payloadSourceTransactionsRoot, 1n),
  };
  const setup = await submitSetupTx({
    lucid: harness.funderLucid,
    contracts: harness.contracts,
    nonceUtxo: harness.nonceUtxo,
    catalogue: harness.catalogue,
    fees: { minFeeA, minFeeB },
    header,
  });
  const prepared = await prepareMinFeeFromTransactions({
    headerHash: setup.headerHash,
    transactions: [
      { nodeTxId: tx.txId, txCbor: tx.canonicalCbor.toString("hex") },
    ],
    expectedTransactionsRoot: block.payloadSourceTransactionsRoot,
    minFeeA,
    minFeeB,
    categoryId: SDK.FRAUD_PROOF_CATALOGUE_CATEGORY_IDS.minFee,
  });
  const refs: readonly [UTxO, UTxO] = [
    (
      await publishPlainReferenceScriptUtxo({
        lucid: harness.funderLucid,
        script: harness.minFee.steps[0].spendingScript,
        label: "min-fee step-01",
      })
    ).utxo,
    (
      await publishPlainReferenceScriptUtxo({
        lucid: harness.funderLucid,
        script: harness.minFee.steps[1].spendingScript,
        label: "min-fee step-02",
      })
    ).utxo,
  ];
  return {
    setup,
    prepared,
    txInclusion: parseSubmitStep01TxInclusion(prepared.tx.txInclusion),
    fieldItemCbors: fieldItemCborsFromHex(prepared.tx.fieldItemCbors),
    refs,
  };
};

describe("min-fee Tier-3 9x32KB simultaneous certification and Tier-1 overflow promotion", () => {
  it("convicts a real Midgard tx with all 9 fields (0..8) at ~32 KB Tier-3 certified simultaneously under 16,384 B", async () => {
    const harness = await makeHarness();
    const scenario = await setupFullFieldScenario({
      harness,
      minFeeA: 44n,
      minFeeB: 155_381n,
      txInput: {
        fee: 200_000n,
        // Field 0: 819 spend inputs -> 3 + 819 * 40 = 32,763 B
        spendInputs: Array.from({ length: 819 }, (_, index) =>
          outRefCbor(0x10, BigInt(index)),
        ),
        // Field 1: 819 reference inputs -> 3 + 819 * 40 = 32,763 B
        referenceInputs: Array.from({ length: 819 }, (_, index) =>
          outRefCbor(0x20, BigInt(index)),
        ),
        // Field 2: 2 outputs (16,381 + 16,380) -> 1 + 16,384 + 16,383 = 32,768 B
        outputs: [largeOutputCbor(16_334, 0x21), largeOutputCbor(16_333, 0x22)],
        // Field 3: 1,092 required observers -> 3 + 1,092 * 30 = 32,763 B
        requiredObservers: Array.from({ length: 1_092 }, (_, index) =>
          ascendingHash(0x30, 28, index),
        ),
        // Field 4: 1,092 required signers -> 3 + 1,092 * 30 = 32,763 B
        requiredSigners: Array.from({ length: 1_092 }, (_, index) =>
          ascendingHash(0x40, 28, index),
        ),
        // Field 5: 910 canonical mint policies -> 3 + 910 * 36 = 32,763 B
        mintPolicyItems: Array.from({ length: 910 }, (_, index) =>
          encodeMidgardMintPolicyItem({
            policyId: ascendingHash(0x50, 28, index),
            assets: [{ assetName: Buffer.alloc(0), quantity: 1n }],
          }),
        ),
        // Field 6: 2 PlutusV3 scripts (16,381 + 16,380) -> 32,768 B
        scriptWitnesses: [
          largeScriptWitnessCbor(16_376, 0x61),
          largeScriptWitnessCbor(16_375, 0x62),
        ],
        // Field 7: 318 address witnesses -> 3 + 318 * 103 = 32,757 B
        addressWitnesses: Array.from({ length: 318 }, (_, index) => ({
          verification_key: ascendingHash(0x70, 32, index).toString("hex"),
          signature: ascendingHash(0x71, 64, index).toString("hex"),
        })),
        // Field 8: 2 redeemers (16,381 + 16,380) -> 32,768 B
        redeemerWitnesses: [
          largeRedeemerCbor(16_372, 0x81),
          largeRedeemerCbor(16_371, 0x82),
        ],
      },
    });

    // Every single one of the 9 fields is ~32 KB (> 15,148 B Tier-3 threshold, <= 32,768 B cap).
    for (const [fieldIndex, items] of scenario.fieldItemCbors.entries()) {
      const length = encodeMidgardFieldPreimage(items).length;
      expect(length, `field ${fieldIndex.toString()}`).toBeGreaterThan(
        MIDGARD_CHUNK_BYTES_K,
      );
      expect(length, `field ${fieldIndex.toString()}`).toBeGreaterThanOrEqual(
        32_700,
      );
      expect(length, `field ${fieldIndex.toString()}`).toBeLessThanOrEqual(
        MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES,
      );
    }

    const init = await initThread(harness, scenario);
    const bound = await advanceStep01(harness, scenario, init.nextThreadOutRef);

    // Publish chunks and mint all 9 real §8.6 field_preimage_certificate UTxOs.
    const { witnessSet } = scenario.prepared.tx;
    const witnessSetCompactCbor = encodeMidgardNativeTxWitnessSetCompact({
      addrTxWitsHash: Buffer.from(witnessSet.addr_tx_wits_hash, "hex"),
      scriptTxWitsHash: Buffer.from(witnessSet.script_tx_wits_hash, "hex"),
      redeemerTxWitsHash: Buffer.from(witnessSet.redeemer_tx_wits_hash, "hex"),
    }).toString("hex");
    const preimageCertificate = harness.contracts.fieldPreimageCertificate;
    const { utxo: preimageCertificateReference } =
      await publishPlainReferenceScriptUtxo({
        lucid: harness.funderLucid,
        script: preimageCertificate.mintingScript,
        label: "field preimage certificate (9x32KB)",
      });

    const certificateUtxos: UTxO[] = [];
    for (const [fieldIndex, items] of scenario.fieldItemCbors.entries()) {
      const label = `min-fee 9x32KB field ${fieldIndex.toString()}`;
      const planned = planFaultProofFieldOpening({
        anchorSourceKind: 0n,
        fieldIndex,
        anchorTxId: scenario.prepared.tx.nodeTxId,
        nativeTxCompactCbor: scenario.prepared.tx.nativeTxCompactCbor,
        itemCbors: items,
        owner: harness.proverSigner.paymentKeyHash,
        ...(fieldIndex < 6
          ? {}
          : {
              witnessSet,
              anchorWitnessSetHash:
                scenario.prepared.tx.nativeTx.witness_set_hash,
            }),
        label,
      });
      expect(planned.plan.tier).toBe("Certified");
      const chunkUtxos = await publishFieldCarriage({
        lucid: harness.proverLucid,
        signer: harness.proverSigner,
        planned,
        publisherAddress: harness.proverSigner.proofMaterialsAddress,
        label,
      });
      const { certificateUtxo } = await certifyFieldCarriage({
        lucid: harness.proverLucid,
        network,
        signer: harness.proverSigner,
        planned,
        certificatePolicyId: preimageCertificate.policyId,
        certificateMintingScript: preimageCertificate.mintingScript,
        certificateReferenceScriptUtxo: preimageCertificateReference,
        chunkUtxos,
        compactCbor: scenario.prepared.tx.nativeTxCompactCbor,
        witnessSetCompactCbor,
      });
      certificateUtxos.push(certificateUtxo);
    }
    expect(certificateUtxos).toHaveLength(9);

    // Run `min_fee/step_02` with ZERO chunk UTxOs supplied (O(1) cert-only!).
    const convicted = await captureEmulatorSubmission(harness.emulator, () =>
      submitTurns(buildMinFeeStep02, {
        lucid: harness.proverLucid,
        contracts: harness.minFee,
        categoryId: harness.category.categoryId,
        signer: harness.proverSigner,
        threadOutRef: bound.nextThreadOutRef,
        nativeTxCompactCbor: scenario.prepared.tx.nativeTxCompactCbor,
        witnessSet,
        fieldItemCbors: scenario.fieldItemCbors,
        referenceScriptUtxo: scenario.refs[1],
        witnessReferenceScripts: harness.witnessReferenceScripts,
        existingPublicationUtxos: [],
        certificateUtxos,
        publishMissingCarriages: false,
      }),
    );

    expect(convicted.measurement.completeSignedBytes).toBeLessThan(
      L1_MAX_TX_BYTES,
    );
    // 9 certificate UTxOs + 3 reference scripts (step_02, computation_thread, fraud_proof) = 12.
    expect(convicted.measurement.referenceInputCount).toBe(12);
    expect(convicted.measurement.executionMemory).toBeLessThanOrEqual(
      RESERVED_MEMORY,
    );
    expect(convicted.measurement.executionSteps).toBeLessThanOrEqual(
      RESERVED_CPU,
    );

    const finalized = convicted.result;
    expect(finalized.fieldCarriageTiers).toEqual(Array(9).fill("Certified"));
    expect(finalized.fee).toBe(200_000n);
    expect(finalized.minimumFee).toBeGreaterThan(finalized.fee);
    for (const length of finalized.fieldPreimageLengths) {
      expect(length).toBeGreaterThanOrEqual(32_700);
      expect(length).toBeLessThanOrEqual(
        MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES,
      );
    }

    const proofUtxo = await expectSingleUtxoWithUnit(
      harness.proverLucid,
      harness.minFee.fraudProof.spendingScriptAddress,
      finalized.fraudProofUnit,
    );
    expect(outRefLabel(proofUtxo)).toBe(finalized.fraudProofOutRef);
    expect(
      Data.from(proofUtxo.datum!, SDKFraudProof.FraudProofTokenDatum),
    ).toStrictEqual({ fraud_prover: harness.proverSigner.paymentKeyHash });
  }, 1_800_000);

  it("auto-promotes aggregate Tier-1 inline overflow fields to Tier-2 on normal transactions", async () => {
    const harness = await makeHarness();
    // Five ~3,500 B fields: each is far below the 14,336 B individual Tier-1
    // threshold, yet together (~17,500 B) they would overflow Cardano's 16,384 B
    // maxTxSize if left inline.
    const scenario = await setupFullFieldScenario({
      harness,
      minFeeA: 44n,
      minFeeB: 155_381n,
      txInput: {
        fee: 1_000n,
        spendInputs: Array.from({ length: 88 }, (_, index) =>
          outRefCbor(0x11, BigInt(index)),
        ),
        referenceInputs: Array.from({ length: 88 }, (_, index) =>
          outRefCbor(0x12, BigInt(index)),
        ),
        requiredObservers: Array.from({ length: 118 }, (_, index) =>
          ascendingHash(0x13, 28, index),
        ),
        requiredSigners: Array.from({ length: 118 }, (_, index) =>
          ascendingHash(0x14, 28, index),
        ),
        scriptWitnesses: [largeScriptWitnessCbor(3_500, 0x15)],
      },
    });
    const lengths = scenario.fieldItemCbors.map(
      (items) => encodeMidgardFieldPreimage(items).length,
    );
    for (const length of lengths) {
      expect(length).toBeLessThanOrEqual(
        MIDGARD_MAX_TIER1_REDEEMER_PREIMAGE_BYTES,
      );
    }
    expect(lengths.reduce((sum, n) => sum + n, 0)).toBeGreaterThan(
      L1_MAX_TX_BYTES,
    );

    const init = await initThread(harness, scenario);
    const bound = await advanceStep01(harness, scenario, init.nextThreadOutRef);
    const convicted = await captureEmulatorSubmission(harness.emulator, () =>
      submitTurns(buildMinFeeStep02, {
        lucid: harness.proverLucid,
        contracts: harness.minFee,
        categoryId: harness.category.categoryId,
        signer: harness.proverSigner,
        threadOutRef: bound.nextThreadOutRef,
        nativeTxCompactCbor: scenario.prepared.tx.nativeTxCompactCbor,
        witnessSet: scenario.prepared.tx.witnessSet,
        fieldItemCbors: scenario.fieldItemCbors,
        referenceScriptUtxo: scenario.refs[1],
        witnessReferenceScripts: harness.witnessReferenceScripts,
        publishCarriages: false,
      }),
    );

    // The final submission is step_02 itself and stays under 16,384 B.
    expect(convicted.measurement.completeSignedBytes).toBeLessThan(
      L1_MAX_TX_BYTES,
    );
    const finalized = convicted.result;
    expect(
      finalized.fieldCarriageTiers.some((tier) => tier === "RawUtxo"),
    ).toBe(true);
    const remainingInlineBytes = finalized.fieldCarriageTiers.reduce(
      (sum, tier, index) =>
        tier === "Inline" ? sum + finalized.fieldPreimageLengths[index]! : sum,
      0,
    );
    expect(remainingInlineBytes).toBeLessThanOrEqual(
      MIN_FEE_MAX_AGGREGATE_INLINE_PREIMAGE_BYTES,
    );
    const proofUtxo = await expectSingleUtxoWithUnit(
      harness.proverLucid,
      harness.minFee.fraudProof.spendingScriptAddress,
      finalized.fraudProofUnit,
    );
    expect(outRefLabel(proofUtxo)).toBe(finalized.fraudProofOutRef);
  }, 600_000);
});
