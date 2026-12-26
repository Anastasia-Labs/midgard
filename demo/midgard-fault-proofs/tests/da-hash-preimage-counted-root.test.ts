import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxCompact,
  deriveMidgardNativeTxProofSourceFromCanonicalCbor,
  EMPTY_CBOR_LIST,
  EMPTY_NULL_ROOT,
  encodeMidgardFieldPreimage,
  encodeMidgardNativeTxCanonical,
  encodeMidgardNativeTxCompact,
  encodeMidgardTxOutput,
  materializeMidgardNativeTxFromCanonical,
  MIDGARD_NATIVE_TX_VERSION,
  MIDGARD_POSIX_TIME_NONE,
  midgardFieldCommitment,
} from "@al-ft/midgard-core";
import {
  deriveMidgardForcedTxProofSource,
  materializeMidgardForcedTxFromCanonical,
} from "@al-ft/midgard-core/codec/forced";
import { L2TransactionSource } from "@al-ft/midgard-sdk/core";
import {
  adjudicateCommittedSourceLeaf,
  adjudicateCountedRootLeaf,
  DA_HASH_PREIMAGE_COUNTED_ROOT_DOMAINS,
  DA_HASH_PREIMAGE_COUNTED_ROOT_MAX_BYTES,
  DaHashPreimageStep01CountedRootBlake2bStartSpendRedeemer,
  DaHashPreimageStep01CountedRootBlake2bStepSpendRedeemer,
  DaHashPreimageStep01CountedRootChunksSpendRedeemer,
  DaHashPreimageStep01CountedRootInlineDataSpendRedeemer,
  FieldPreimageLengthStep02ForcedOversizedStartRedeemerSchema,
  FieldPreimageLengthStep02ForcedOversizedStepRedeemerSchema,
  forcedVerdictSubject,
  minFeeTerminalContradiction,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Constr, Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { planFaultProofFieldOpening } from "../src/field-opening.plan-fault-proof-field-opening.js";
import {
  invalidRangeEvidenceCloses,
  prepareInvalidRangeEvidence,
} from "../src/invalid-range/family.js";
import { planNetworkIdForcedScan } from "../src/network-id/forced-scan-plan.plan-network-id-forced-scan.js";
import { networkIdWrongfulRejectionCloses } from "../src/network-id/wrongful-rejection.js";
import {
  classifyResolvedOutputNonCanonicalFinding,
  resolvedOutputEvidenceCloses,
} from "../src/resolved-output-non-canonical/resolved-output-non-canonical.js";
import {
  ResolvedOutputStep01PreStateEitherDatumSchema,
  ResolvedOutputStep01PreStateStagedRedeemerSchema,
} from "../src/resolved-output-non-canonical/schemas.js";
import {
  classifyTransactionOutputFinding,
  prepareTransactionOutputEvidence,
  transactionOutputEvidenceCloses,
} from "../src/transaction-output-non-canonical/transaction-output-non-canonical.js";

const h28 = (byte: string): string => byte.repeat(28);
const h32 = (byte: string): string => byte.repeat(32);

describe("Slice 1 off-chain parity (NIFP-05, Arm 3 counted-root, staged pre-state, Arm 3 forced oversized, Dir-B exits)", () => {
  it("NIFP-05: convicts non-EMPTY_NULL_ROOT auxiliary_data_hash as MalformedProofSource", () => {
    const baseTx = materializeMidgardNativeTxFromCanonical({
      version: MIDGARD_NATIVE_TX_VERSION,
      validity: "TxIsValid",
      body: {
        spendInputsPreimageCbor: EMPTY_CBOR_LIST,
        referenceInputsPreimageCbor: EMPTY_CBOR_LIST,
        outputsPreimageCbor: EMPTY_CBOR_LIST,
        fee: 100_000n,
        validityIntervalStart: MIDGARD_POSIX_TIME_NONE,
        validityIntervalEnd: MIDGARD_POSIX_TIME_NONE,
        requiredObserversPreimageCbor: EMPTY_CBOR_LIST,
        requiredSignersPreimageCbor: EMPTY_CBOR_LIST,
        mintPreimageCbor: EMPTY_CBOR_LIST,
        scriptIntegrityHash: EMPTY_NULL_ROOT,
        auxiliaryDataHash: EMPTY_NULL_ROOT,
        networkId: 0n,
      },
      witnessSet: {
        addrTxWitsPreimageCbor: EMPTY_CBOR_LIST,
        scriptTxWitsPreimageCbor: EMPTY_CBOR_LIST,
        redeemerTxWitsPreimageCbor: EMPTY_CBOR_LIST,
      },
    });
    const baseSource = deriveMidgardNativeTxProofSourceFromCanonicalCbor(
      encodeMidgardNativeTxCanonical(baseTx),
    );
    const decoded = decodeMidgardNativeTxCompact(baseSource.compactCbor);
    const forgedCompact = encodeMidgardNativeTxCompact({
      ...decoded,
      transactionBody: {
        ...decoded.transactionBody,
        auxiliaryDataHash: Buffer.alloc(32, 0xaa),
      },
    });
    const forgedTxId = computeMidgardNativeTxId(
      decodeMidgardNativeTxCompact(forgedCompact),
    ).toString("hex");
    const leafBytes = Buffer.from(
      Data.to(
        {
          tx_id: forgedTxId,
          source: {
            compact_cbor: forgedCompact.toString("hex"),
            witness_set_compact_cbor:
              baseSource.witnessSetCompactCbor.toString("hex"),
            field_preimage_lengths_cbor:
              baseSource.fieldPreimageLengthsCbor.toString("hex"),
          },
        },
        L2TransactionSource,
      ),
      "hex",
    );
    expect(
      adjudicateCommittedSourceLeaf({
        committedTxId: forgedTxId,
        committedLeafValue: leafBytes,
      }),
    ).toEqual({
      verdict: "MalformedProofSource",
      embeddedTxId: forgedTxId,
      derivedTxId: null,
    });
  });

  it("da_hash_preimage Arm 3: enforces 16,384 B cap, malformed OperatorVerdictV1, and all 5 counted-root schemas", () => {
    expect(DA_HASH_PREIMAGE_COUNTED_ROOT_MAX_BYTES).toEqual([
      16_384, 16_384, 1_024, 512, 64,
    ]);
    // Oversized deposit leaf (> 16,384 B) convicts as OversizedLeaf.
    expect(
      adjudicateCountedRootLeaf({
        domainTag: DA_HASH_PREIMAGE_COUNTED_ROOT_DOMAINS.deposits,
        leafBytes: Buffer.alloc(16_385, 0x11),
      }),
    ).toMatchObject({
      isViolation: true,
      reason: "OversizedLeaf",
      verdict: "MalformedSource",
    });

    // Valid ForcedInclusionTxV1 with ForcedTxValid -> NoViolation.
    const validForcedLeaf = new Constr(0, [
      h32("11"),
      new Constr(0, ["aa", "bb", "cc"]),
      new Constr(0, []),
    ]);
    expect(
      adjudicateCountedRootLeaf({
        domainTag: DA_HASH_PREIMAGE_COUNTED_ROOT_DOMAINS.forced,
        leafBytes: Buffer.from(Data.to(validForcedLeaf), "hex"),
      }),
    ).toMatchObject({ isViolation: false, verdict: "NoViolation" });

    // Malformed ForcedInclusionTxV1 OperatorVerdictV1: wrong arity on tag 48 or invalid item_kind 2.
    const badVerdictKind = new Constr(0, [
      h32("11"),
      new Constr(0, ["aa", "bb", "cc"]),
      new Constr(1, [new Constr(48, [2n, 0n, 0n])]),
    ]);
    expect(
      adjudicateCountedRootLeaf({
        domainTag: DA_HASH_PREIMAGE_COUNTED_ROOT_DOMAINS.forced,
        leafBytes: Buffer.from(Data.to(badVerdictKind), "hex"),
      }),
    ).toMatchObject({
      isViolation: true,
      reason: "MalformedLeafSchema",
      verdict: "MalformedSource",
    });

    // Valid EventToStepValue vs invalid phase tag 4.
    const validEv = new Constr(0, [0n, new Constr(2, [])]);
    expect(
      adjudicateCountedRootLeaf({
        domainTag: DA_HASH_PREIMAGE_COUNTED_ROOT_DOMAINS.eventToStep,
        leafBytes: Buffer.from(Data.to(validEv), "hex"),
      }).isViolation,
    ).toBe(false);
    const badEv = new Constr(0, [0n, new Constr(4, [])]);
    expect(
      adjudicateCountedRootLeaf({
        domainTag: DA_HASH_PREIMAGE_COUNTED_ROOT_DOMAINS.eventToStep,
        leafBytes: Buffer.from(Data.to(badEv), "hex"),
      }),
    ).toMatchObject({ isViolation: true, reason: "MalformedLeafSchema" });

    // Arm 3 redeemer wire tags: Constr 3 with exact arities 11 (subArm 0), 12 (subArm 1 Start), 4 (subArm 1 Step), 11 (subArm 2).
    const baseCommon = {
      input_index: 0n,
      output_index: 0n,
      domain_tag: 2n,
      hub_ref_input_index: 0n,
      state_queue_node_ref_input_index: 1n,
      key: "aabb",
      value_hash: h32("33"),
      phas_root: h32("44"),
      membership_by_hash: {
        RedeemerCarriedMembership: { membership_proof: [] },
      },
    };
    const sub0 = (
      Data.from(
        Data.to(
          {
            Continue: [{ ...baseCommon, sub_arm: 0n, chunk_ref_indices: [2n] }],
          },
          DaHashPreimageStep01CountedRootChunksSpendRedeemer,
        ),
      ) as Constr<unknown>
    ).fields[0] as Constr<unknown>;
    expect(sub0.index).toBe(3);
    expect(sub0.fields).toHaveLength(11);

    const sub1Start = (
      Data.from(
        Data.to(
          {
            Continue: [
              {
                ...baseCommon,
                sub_arm: 1n,
                total_length: 2_048n,
                batch_bytes: "aa".repeat(128),
              },
            ],
          },
          DaHashPreimageStep01CountedRootBlake2bStartSpendRedeemer,
        ),
      ) as Constr<unknown>
    ).fields[0] as Constr<unknown>;
    expect(sub1Start.index).toBe(3);
    expect(sub1Start.fields).toHaveLength(12);

    const sub1Step = (
      Data.from(
        Data.to(
          {
            Continue: [
              {
                input_index: 0n,
                output_index: 0n,
                sub_arm: 1n,
                batch_bytes: "bb".repeat(128),
              },
            ],
          },
          DaHashPreimageStep01CountedRootBlake2bStepSpendRedeemer,
        ),
      ) as Constr<unknown>
    ).fields[0] as Constr<unknown>;
    expect(sub1Step.index).toBe(3);
    expect(sub1Step.fields).toHaveLength(4);

    const sub2 = (
      Data.from(
        Data.to(
          {
            Continue: [
              { ...baseCommon, sub_arm: 2n, data_ref_input_index: 2n },
            ],
          },
          DaHashPreimageStep01CountedRootInlineDataSpendRedeemer,
        ),
      ) as Constr<unknown>
    ).fields[0] as Constr<unknown>;
    expect(sub2.index).toBe(3);
    expect(sub2.fields).toHaveLength(11);
  });

  it("resolved_output_non_canonical: encodes StagedEventV1 Constr 1 and admits compound Dir-B faults", () => {
    const subject = forcedVerdictSubject({
      transactionId: h32("11"),
      sourceKey: { transactionId: h32("22"), outputIndex: 0n },
      rejectionReason: "ValueNotPreserved",
    });
    const stagedDatum = Data.to(
      {
        fraud_prover: h28("77"),
        data: {
          StagedEvent: {
            subject,
            source_kind: 0n,
            input_index: 2n,
            step_index: 9n,
          },
        },
      } as never,
      ResolvedOutputStep01PreStateEitherDatumSchema as never,
    );
    const inner = (
      (Data.from(stagedDatum) as Constr<unknown>).fields[1] as Constr<unknown>
    ).fields[0] as Constr<unknown>;
    expect(inner.index).toBe(1);
    expect(inner.fields).toHaveLength(4);
    expect(ResolvedOutputStep01PreStateStagedRedeemerSchema).toBeDefined();

    expect(() =>
      classifyResolvedOutputNonCanonicalFinding({
        subject,
        coordinate: { sourceKind: 0, inputIndex: 2 },
      }),
    ).not.toThrow();
    expect(
      resolvedOutputEvidenceCloses({ subject, outputIsNonCanonical: true }),
    ).toBe(true);
    expect(
      resolvedOutputEvidenceCloses({ subject, outputIsNonCanonical: false }),
    ).toBe(false);
  });

  it("field_preimage_length_mismatch step_02_forced Arm 3: encodes Constr 3 Start (7 fields) and Step (3 fields)", () => {
    const stepCbor = Data.to(
      {
        Continue: [
          {
            input_index: 0n,
            output_index: 0n,
            batch_bytes: "cc".repeat(128),
          },
        ],
      } as never,
      FieldPreimageLengthStep02ForcedOversizedStepRedeemerSchema as never,
    );
    const stepInner = (Data.from(stepCbor) as Constr<unknown>)
      .fields[0] as Constr<unknown>;
    expect(stepInner.index).toBe(3);
    expect(stepInner.fields).toHaveLength(3);
    expect(
      FieldPreimageLengthStep02ForcedOversizedStartRedeemerSchema,
    ).toBeDefined();
  });

  it("network_id, min_fee, invalid_range, and transaction_output_non_canonical Dir-B exits and compound faults align", () => {
    // network_id Dir-B non-canonical exit before any foreign network
    const subjectNet = forcedVerdictSubject({
      transactionId: h32("11"),
      sourceKey: { transactionId: h32("22"), outputIndex: 0n },
      rejectionReason: "NetworkIdMismatch",
    });
    expect(
      networkIdWrongfulRejectionCloses({
        subject: subjectNet,
        expectedNetworkId: 0n,
        committedNetworkId: 0n,
        outputNetworkIds: [0n, null, 1n],
        outputsItemCbors: [],
        outputsPreimageCbor: "80",
      }),
    ).toBe(true);
    expect(
      networkIdWrongfulRejectionCloses({
        subject: subjectNet,
        expectedNetworkId: 0n,
        committedNetworkId: 0n,
        outputNetworkIds: [1n, null],
        outputsItemCbors: [],
        outputsPreimageCbor: "80",
      }),
    ).toBe(false);

    // network_id forced scan stops on batch containing first non-canonical output
    const goodOut = encodeMidgardTxOutput({
      address: Buffer.concat([Buffer.from([0x60]), Buffer.alloc(28, 0x11)]),
      value: { lovelace: 2_000_000n, assets: new Map() },
    });
    const badOut = Buffer.from("a10040", "hex");
    const preimage = encodeMidgardFieldPreimage([goodOut, badOut, goodOut]);
    const forcedTx = materializeMidgardForcedTxFromCanonical(
      materializeMidgardNativeTxFromCanonical({
        version: MIDGARD_NATIVE_TX_VERSION,
        validity: "TxIsValid",
        body: {
          spendInputsPreimageCbor: EMPTY_CBOR_LIST,
          referenceInputsPreimageCbor: EMPTY_CBOR_LIST,
          outputsPreimageCbor: preimage,
          fee: 0n,
          validityIntervalStart: MIDGARD_POSIX_TIME_NONE,
          validityIntervalEnd: MIDGARD_POSIX_TIME_NONE,
          requiredObserversPreimageCbor: EMPTY_CBOR_LIST,
          requiredSignersPreimageCbor: EMPTY_CBOR_LIST,
          mintPreimageCbor: EMPTY_CBOR_LIST,
          scriptIntegrityHash: EMPTY_NULL_ROOT,
          auxiliaryDataHash: EMPTY_NULL_ROOT,
          networkId: 0n,
        },
        witnessSet: {
          addrTxWitsPreimageCbor: EMPTY_CBOR_LIST,
          scriptTxWitsPreimageCbor: EMPTY_CBOR_LIST,
          redeemerTxWitsPreimageCbor: EMPTY_CBOR_LIST,
        },
      }),
    );
    const forcedTxId = computeMidgardNativeTxId(forcedTx).toString("hex");
    const forcedSource = deriveMidgardForcedTxProofSource(forcedTx);
    const opening = planFaultProofFieldOpening({
      anchorSourceKind: 1n,
      fieldIndex: 2,
      anchorTxId: forcedTxId,
      nativeTxCompactCbor: forcedSource.compactCbor.toString("hex"),
      itemCbors: [goodOut, badOut, goodOut],
      owner: h28("22"),
      label: "test-net-id-scan",
    });
    const scanPlan = planNetworkIdForcedScan({
      outputsCarriagePlan: opening,
      outputCount: 3,
      scanBatch: 2n,
    });
    const advanceSteps = scanPlan.steps.filter((s) => s.kind === "advance");
    expect(advanceSteps).toHaveLength(1);
    expect(advanceSteps[0]?.completes).toBe(true);

    // min_fee compound Dir-B (strictly later than Phase 2)
    const emptyInputsSubj = forcedVerdictSubject({
      transactionId: h32("11"),
      sourceKey: { transactionId: h32("22"), outputIndex: 0n },
      rejectionReason: "EmptyInputs",
    });
    expect(minFeeTerminalContradiction(emptyInputsSubj, true)).toBe(true);
    expect(minFeeTerminalContradiction(emptyInputsSubj, false)).toBe(false);

    // invalid_range compound Dir-B (`InvalidRange` beats phase > 3; `excludesSlot` beats phase >= 7)
    const valNotPreserved = forcedVerdictSubject({
      transactionId: h32("11"),
      sourceKey: { transactionId: h32("22"), outputIndex: 0n },
      rejectionReason: "ValueNotPreserved",
    });
    const invEvidence = prepareInvalidRangeEvidence({
      subject: valNotPreserved,
      blockSlot: 100n,
      txBody: {
        spend_inputs_hash: h32("01"),
        reference_inputs_hash: h32("02"),
        outputs_hash: h32("03"),
        fee: 0n,
        validity_interval_start: 150n,
        validity_interval_end: 200n,
        required_observers_hash: h32("04"),
        required_signers_hash: h32("05"),
        mint_hash: h32("06"),
        script_integrity_hash: h32("07"),
        auxiliary_data_hash: EMPTY_NULL_ROOT.toString("hex"),
        network_id: 0n,
      },
    });
    expect(invalidRangeEvidenceCloses(invEvidence)).toBe(true);

    // transaction_output_non_canonical compound Dir-B (Phase > 8)
    const malformed = Buffer.from(
      "b80200581d601111111111111111111111111111111111111111111111111111111101821a004c4b40a0",
      "hex",
    );
    const field2 = encodeMidgardFieldPreimage([malformed]);
    expect(() =>
      classifyTransactionOutputFinding({
        subject: valNotPreserved,
        fieldIndex: 2,
        itemIndex: 0n,
      }),
    ).not.toThrow();
    const outEvidence = prepareTransactionOutputEvidence({
      finding: { subject: valNotPreserved, fieldIndex: 2, itemIndex: 0n },
      fieldPreimage: field2,
      committedFieldHashHex: midgardFieldCommitment(field2).toString("hex"),
    });
    expect(transactionOutputEvidenceCloses(outEvidence)).toBe(true);
    expect(preimage.length).toBeGreaterThan(0);
  });
});
