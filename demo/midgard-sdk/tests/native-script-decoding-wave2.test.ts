import { Constr, Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import type { OutputReference } from "../src/common.js";
import {
  decodeNativeScriptDecodingScanStepDatum,
  encodeNativeScriptDecodingScanStepDatum,
  isNativeScriptDecodingCompoundScanState,
  NATIVE_SCRIPT_DECODING_CLASS_PENDING,
  NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_ACCEPTANCE,
  NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_REJECTION,
  NATIVE_SCRIPT_DECODING_OUTPOINT_SOURCE_REFERENCE,
  NATIVE_SCRIPT_DECODING_SOURCE_KIND_FORCED,
  NATIVE_SCRIPT_DECODING_SOURCE_KIND_NORMAL,
  nativeScriptDecodingBoundDescriptorState,
  nativeScriptDecodingCompoundPreBindScanState,
  NativeScriptDecodingCompoundScanThreadState,
  NativeScriptDecodingCompoundStepDatum,
  nativeScriptDecodingOpenedSubjectState,
  nativeScriptDecodingPreBindScanState,
  NativeScriptDecodingStagedBindState,
  NativeScriptDecodingStep02SpendRedeemer,
  NativeScriptDecodingStep02StagedDatum,
  NativeScriptDecodingStep02StagedSpendRedeemer,
} from "../src/fraud-proof/native-script-decoding.js";
import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
} from "../src/fraud-proof/proof-thread-substrate.js";
import type { EventKey, Header } from "../src/ledger-state.js";
import { ROOT_DOMAINS } from "../src/transition-trace.js";

const H28 = "aa".repeat(28);
const H32_A = "11".repeat(32);
const H32_B = "22".repeat(32);
const H32_C = "33".repeat(32);
const ORDER_KEY: OutputReference = { transactionId: H32_A, outputIndex: 0n };

const SAMPLE_HEADER: Header = {
  prevUtxosRoot: H32_A,
  utxosRoot: H32_B,
  transactionsRoot: H32_C,
  depositsRoot: H32_A,
  withdrawalsRoot: H32_B,
  forcedTransactionsRoot: H32_C,
  transitionTraceRoot: H32_A,
  eventToStepRoot: H32_B,
  validationTracesRoot: H32_C,
  withdrawalCount: 0n,
  l2TransactionCount: 1n,
  forcedTransactionCount: 1n,
  depositCount: 0n,
  totalEventCount: 2n,
  transitionStepCount: 2n,
  validationTraceCount: 0n,
  startTime: 1_000n,
  endTime: 2_000n,
  blockSlot: 10n,
  expectedNetworkId: 0n,
  minFeeA: 0n,
  minFeeB: 0n,
  totalFees: 0n,
  prevHeaderHash: H28,
  operatorVkey: H28,
  protocolVersion: 1n,
};

describe("native-script-decoding Wave-2 staged and compound codecs", () => {
  it("encodes and round-trips all four StagedBindState tags with exact Constr layout", () => {
    const acceptedSubject = acceptedVerdictSubject(H32_B);
    const forcedSubject = forcedVerdictSubject({
      transactionId: H32_B,
      sourceKey: ORDER_KEY,
      rejectionReason: "ValueNotPreserved",
    });
    const states: readonly [
      NativeScriptDecodingStagedBindState,
      number,
      number,
    ][] = [
      [{ BoundAccepted: { subject: acceptedSubject } }, 0, 1],
      ["PendingForced", 1, 0],
      [
        {
          OpenedForced: {
            subject: forcedSubject,
            body_network_mismatch: true,
          },
        },
        2,
        2,
      ],
      [
        {
          StagedEvent: {
            subject: forcedSubject,
            step_index: 3n,
            body_network_mismatch: false,
          },
        },
        3,
        3,
      ],
    ];

    for (const [state, expectedTag, expectedArity] of states) {
      const cbor = Data.to(state, NativeScriptDecodingStagedBindState);
      const raw = Data.from(cbor);
      expect(raw).toBeInstanceOf(Constr);
      expect((raw as Constr<unknown>).index).toBe(expectedTag);
      expect((raw as Constr<unknown>).fields).toHaveLength(expectedArity);
      expect(
        Data.from(cbor, NativeScriptDecodingStagedBindState),
      ).toStrictEqual(state);

      const datumCbor = Data.to(
        { fraud_prover: H28, data: state },
        NativeScriptDecodingStep02StagedDatum,
      );
      expect(
        Data.from(datumCbor, NativeScriptDecodingStep02StagedDatum),
      ).toStrictEqual({ fraud_prover: H28, data: state });
    }
  });

  it("matches Arm 0 bytes with legacy Step02SpendRedeemer and encodes Arms 1..3", () => {
    const eventKey: EventKey = { L2TransactionEventKey: { tx_id: H32_B } };
    const eventVal = { step_index: 0n, phase: "L2Transaction" as const };
    const stepVal = {
      schema_version: 1n,
      step_index: 0n,
      event_key: eventKey,
      phase: "L2Transaction" as const,
      pre_utxos_root: H32_A,
      post_utxos_root: H32_B,
      pre_fees_collected: 0n,
      post_fees_collected: 0n,
    };
    const inlineFields = {
      input_index: 0n,
      output_index: 0n,
      header: SAMPLE_HEADER,
      event_to_step_membership: {
        root: H32_B,
        phas_root: H32_B,
        count: 1n,
        domain: ROOT_DOMAINS.eventToStep,
        key: eventKey,
        value: eventVal,
        proof: [],
      },
      transition_step_membership: {
        root: H32_A,
        phas_root: H32_A,
        count: 1n,
        domain: ROOT_DOMAINS.transitionTrace,
        key: 0n,
        value: stepVal,
        proof: [],
      },
      forced_membership: null,
      chosen_outpoint_source_kind: 1n,
      chosen_outpoint_cursor: 0n,
    };
    const legacyHex = Data.to(
      { Continue: [inlineFields] },
      NativeScriptDecodingStep02SpendRedeemer,
    );
    const arm0Hex = Data.to(
      { Continue: [{ InlineBind: inlineFields }] },
      NativeScriptDecodingStep02StagedSpendRedeemer,
    );
    expect(arm0Hex).toBe(legacyHex);

    const arm1Hex = Data.to(
      {
        Continue: [
          {
            OpenForced: {
              input_index: 0n,
              output_index: 0n,
              header: SAMPLE_HEADER,
              forced_membership: {
                phas_root: H32_C,
                key: ORDER_KEY,
                value: {
                  tx_id: H32_B,
                  submitted_source: {
                    compact_cbor: "a0",
                    witness_set_compact_cbor: "a0",
                    field_preimage_lengths_cbor: "80",
                  },
                  verdict: "ForcedTxValid",
                },
                proof: [],
              },
            },
          },
        ],
      },
      NativeScriptDecodingStep02StagedSpendRedeemer,
    );
    const arm1Raw = Data.from(arm1Hex) as Constr<Constr<unknown>>;
    expect(arm1Raw.index).toBe(1);
    expect(arm1Raw.fields[0]!.index).toBe(1);
    expect(arm1Raw.fields[0]!.fields).toHaveLength(4);

    const arm2Hex = Data.to(
      {
        Continue: [
          {
            StageEvent: {
              input_index: 0n,
              output_index: 0n,
              header: SAMPLE_HEADER,
              event_to_step_membership: {
                phas_root: H32_B,
                key: eventKey,
                value: eventVal,
                carriage: {
                  PublishedChunkMembership: [
                    { ordered_chunk_reference_input_indices: [1n, 2n] },
                  ],
                },
              },
            },
          },
        ],
      },
      NativeScriptDecodingStep02StagedSpendRedeemer,
    );
    const arm2Raw = Data.from(arm2Hex) as Constr<Constr<unknown>>;
    expect(arm2Raw.fields[0]!.index).toBe(2);
    expect(arm2Raw.fields[0]!.fields).toHaveLength(4);

    const arm3Hex = Data.to(
      {
        Continue: [
          {
            FinishStep: {
              input_index: 0n,
              output_index: 0n,
              header: SAMPLE_HEADER,
              transition_step_membership: {
                phas_root: H32_A,
                key: 0n,
                value: stepVal,
                carriage: {
                  RedeemerCarriedMembership: { membership_proof: [] },
                },
              },
              chosen_outpoint_source_kind: 1n,
              chosen_outpoint_cursor: 0n,
            },
          },
        ],
      },
      NativeScriptDecodingStep02StagedSpendRedeemer,
    );
    const arm3Raw = Data.from(arm3Hex) as Constr<Constr<unknown>>;
    expect(arm3Raw.fields[0]!.index).toBe(3);
    expect(arm3Raw.fields[0]!.fields).toHaveLength(6);
  });

  it("encodes 17-field Constr 0 compound state and preserves suffix across open/bind", () => {
    const subject = forcedVerdictSubject({
      transactionId: H32_B,
      sourceKey: ORDER_KEY,
      rejectionReason: "ValueNotPreserved",
    });
    const compoundPreBind = nativeScriptDecodingCompoundPreBindScanState({
      verifiedTxId: H32_B,
      txOrderId: subject.source_key,
      priorLedgerRoot: H32_A,
      outpointSourceKind: NATIVE_SCRIPT_DECODING_OUTPOINT_SOURCE_REFERENCE,
      outpointCursor: 0n,
      subject,
      bodyNetworkMismatch: false,
    });
    expect(compoundPreBind.direction).toBe(
      NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_REJECTION,
    );
    expect(compoundPreBind.source_kind).toBe(
      NATIVE_SCRIPT_DECODING_SOURCE_KIND_FORCED,
    );
    expect(compoundPreBind.scan_reason_class).toBe(
      NATIVE_SCRIPT_DECODING_CLASS_PENDING,
    );
    expect(isNativeScriptDecodingCompoundScanState(compoundPreBind)).toBe(true);

    const stateCbor = Data.to(
      compoundPreBind,
      NativeScriptDecodingCompoundScanThreadState,
    );
    const rawState = Data.from(stateCbor) as Constr<unknown>;
    expect(rawState.index).toBe(0);
    expect(rawState.fields).toHaveLength(17);

    const opened = Effect.runSync(
      nativeScriptDecodingOpenedSubjectState({
        state: compoundPreBind,
        outpointKeyBytes: "8258205555",
        outputIndex: 0n,
      }),
    );
    const bound = nativeScriptDecodingBoundDescriptorState({
      state: opened,
      referenceScriptLanguage: 0n,
      referenceScriptTotalLength: 36n,
      referenceScriptItemCommitment: H32_C,
    });
    expect(isNativeScriptDecodingCompoundScanState(bound)).toBe(true);
    expect(bound.subject).toStrictEqual(subject);
    expect(bound.body_network_mismatch).toBe(false);

    const compoundDatumCbor = encodeNativeScriptDecodingScanStepDatum({
      fraud_prover: H28,
      data: bound,
    });
    expect(compoundDatumCbor).toBe(
      Data.to(
        { fraud_prover: H28, data: bound },
        NativeScriptDecodingCompoundStepDatum,
      ),
    );
    expect(
      decodeNativeScriptDecodingScanStepDatum(compoundDatumCbor),
    ).toStrictEqual({ fraud_prover: H28, data: bound });

    const standardState = nativeScriptDecodingPreBindScanState({
      direction: NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_ACCEPTANCE,
      sourceKind: NATIVE_SCRIPT_DECODING_SOURCE_KIND_NORMAL,
      verifiedTxId: H32_B,
      txOrderId: "",
      scanReasonClass: NATIVE_SCRIPT_DECODING_CLASS_PENDING,
      priorLedgerRoot: H32_A,
      outpointSourceKind: NATIVE_SCRIPT_DECODING_OUTPOINT_SOURCE_REFERENCE,
      outpointCursor: 0n,
    });
    expect(isNativeScriptDecodingCompoundScanState(standardState)).toBe(false);
    const standardDatumCbor = encodeNativeScriptDecodingScanStepDatum({
      fraud_prover: H28,
      data: standardState,
    });
    expect(
      decodeNativeScriptDecodingScanStepDatum(standardDatumCbor),
    ).toStrictEqual({ fraud_prover: H28, data: standardState });

    const nullDatumCbor = encodeNativeScriptDecodingScanStepDatum({
      fraud_prover: H28,
      data: null,
    });
    expect(
      decodeNativeScriptDecodingScanStepDatum(nullDatumCbor),
    ).toStrictEqual({ fraud_prover: H28, data: null });
  });
});
