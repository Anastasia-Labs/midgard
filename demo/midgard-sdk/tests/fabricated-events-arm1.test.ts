import {
  aikenSerialisedPlutusDataCborPreservingMapOrder,
  replacePlutusConstrFieldCbor,
} from "@al-ft/midgard-core/plutus-data-cbor";
import { Constr, Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  depositCommittedInfoHashFromInlineDataCbor,
  depositCommittedInfoHashTotalCbor,
  FABRICATED_DEPOSIT_MAX_EVENT_LEAF_BYTES,
  FabricatedDepositStep01CarriedSpendRedeemer,
  FabricatedDepositStep02State,
  FabricatedDepositStep04State,
  isFabricatedDepositFault,
} from "../src/fraud-proof/fabricated-deposit.js";
import {
  FABRICATED_WITHDRAWAL_MAX_EVENT_LEAF_BYTES,
  FabricatedWithdrawalStep01CarriedSpendRedeemer,
  FabricatedWithdrawalStep02State,
  FabricatedWithdrawalStep04State,
  isCanonicalWithdrawalInfoDataShape,
  isCanonicalWithdrawalValidityData,
  isFabricatedWithdrawalFault,
  withdrawalCommittedContentHashFromInlineDataCbor,
  withdrawalCommittedContentHashTotalCbor,
} from "../src/fraud-proof/fabricated-withdrawal.js";
import { WithdrawalInfo as WithdrawalInfoType } from "../src/ledger-state.js";
import {
  AUTHENTIC_INCLUSION_TIME,
  AUTHENTIC_WITHDRAWAL_ID,
  AUTHENTIC_WITHDRAWAL_INFO,
  HASH_AUTHENTIC_WITHDRAWAL_CONTENT,
  HEADER_END_TIME,
  HEADER_START_TIME,
  MM_HEADER_HASH,
  VALUE_AUTHENTIC_WITHDRAWAL_INFO,
} from "./fabricated-withdrawal.authentic-withdrawal-info.js";

const h28 = (b: number) => b.toString(16).padStart(2, "0").repeat(28);
const h32 = (b: number) => b.toString(16).padStart(2, "0").repeat(32);

describe("fabricated_deposit & fabricated_withdrawal Step-01 Arm 1 & WithdrawalValidity canonicality", () => {
  it("pins the 16,384 B hard cap and maps oversized leaves to empty sentinel ''", () => {
    expect(FABRICATED_DEPOSIT_MAX_EVENT_LEAF_BYTES).toBe(16_384);
    expect(FABRICATED_WITHDRAWAL_MAX_EVENT_LEAF_BYTES).toBe(16_384);

    const exactCapHex = "ab".repeat(16_384);
    const overCapHex = "ab".repeat(16_385);

    expect(
      Effect.runSync(depositCommittedInfoHashTotalCbor(exactCapHex)),
    ).toHaveLength(64);
    expect(Effect.runSync(depositCommittedInfoHashTotalCbor(overCapHex))).toBe(
      "",
    );
    expect(
      Effect.runSync(withdrawalCommittedContentHashTotalCbor(overCapHex)),
    ).toBe("");
  });

  it("encodes Step-01 Arm 1 redeemers with exact Plutarch constructor tags for all 3 ValueBytesCarriage arms + mpf_chunked_verify", () => {
    const depRefChunks = Data.to(
      {
        Continue: [
          {
            CarriedDepositLeaf: {
              input_index: 0n,
              output_index: 1n,
              hub_ref_input_index: 2n,
              state_queue_node_ref_input_index: 3n,
              committed_deposit_id: AUTHENTIC_WITHDRAWAL_ID,
              value_carriage: {
                RefChunkValueBytes: {
                  ordered_chunk_reference_input_indices: [4n, 5n],
                },
              },
              membership_carriage: {
                phas_root: h32(0xaa),
                membership: {
                  PublishedChunkMembership: [
                    { ordered_chunk_reference_input_indices: [6n, 7n, 8n, 9n] },
                  ],
                },
              },
            },
          },
        ],
      },
      FabricatedDepositStep01CarriedSpendRedeemer,
    );
    const depOuter = Data.from(depRefChunks) as Constr<Data>;
    expect(depOuter.index).toBe(1); // Continue
    const depPayload = depOuter.fields[0] as Constr<Data>;
    expect(depPayload.index).toBe(1); // Arm 1 CarriedDepositLeaf
    expect(depPayload.fields).toHaveLength(7);
    const depValCarr = depPayload.fields[5] as Constr<Data>;
    expect(depValCarr.index).toBe(1); // RefChunkValueBytes
    expect(depValCarr.fields[0]).toEqual([4n, 5n]);
    const depMpfCarr = depPayload.fields[6] as Constr<Data>;
    expect(depMpfCarr.index).toBe(0); // CarriedCountedMembershipByHash
    expect(depMpfCarr.fields[0]).toBe(h32(0xaa));
    const depMpfMode = depMpfCarr.fields[1] as Constr<Data>;
    expect(depMpfMode.index).toBe(1); // PublishedChunkMembership
    expect((depMpfMode.fields[0] as Constr<Data>).index).toBe(0);
    expect((depMpfMode.fields[0] as Constr<Data>).fields[0]).toEqual([
      6n,
      7n,
      8n,
      9n,
    ]);

    const wdrRefInline = Data.to(
      {
        Continue: [
          {
            CarriedWithdrawalLeaf: {
              input_index: 0n,
              output_index: 0n,
              hub_ref_input_index: 1n,
              state_queue_node_ref_input_index: 2n,
              committed_withdrawal_id: AUTHENTIC_WITHDRAWAL_ID,
              value_carriage: {
                RefInlineData: { data_ref_input_index: 3n },
              },
              membership_carriage: {
                phas_root: h32(0xbb),
                membership: {
                  RedeemerCarriedMembership: { membership_proof: [] },
                },
              },
            },
          },
        ],
      },
      FabricatedWithdrawalStep01CarriedSpendRedeemer,
    );
    const wdrPayload = (Data.from(wdrRefInline) as Constr<Data>)
      .fields[0] as Constr<Data>;
    expect(wdrPayload.index).toBe(1);
    expect((wdrPayload.fields[5] as Constr<Data>).index).toBe(2); // RefInlineData
    expect((wdrPayload.fields[5] as Constr<Data>).fields).toEqual([3n]);
    const wdrMpfMode = (wdrPayload.fields[6] as Constr<Data>)
      .fields[1] as Constr<Data>;
    expect(wdrMpfMode.index).toBe(0); // RedeemerCarriedMembership

    const wdrInlineBytes = Data.to(
      {
        Continue: [
          {
            CarriedWithdrawalLeaf: {
              input_index: 0n,
              output_index: 0n,
              hub_ref_input_index: 1n,
              state_queue_node_ref_input_index: 2n,
              committed_withdrawal_id: AUTHENTIC_WITHDRAWAL_ID,
              value_carriage: {
                InlineValueBytes: { bytes: "deadbeef" },
              },
              membership_carriage: {
                phas_root: h32(0xcc),
                membership: {
                  RedeemerCarriedMembership: { membership_proof: [] },
                },
              },
            },
          },
        ],
      },
      FabricatedWithdrawalStep01CarriedSpendRedeemer,
    );
    const inlinePayload = (Data.from(wdrInlineBytes) as Constr<Data>)
      .fields[0] as Constr<Data>;
    expect((inlinePayload.fields[5] as Constr<Data>).index).toBe(0); // InlineValueBytes
    expect((inlinePayload.fields[5] as Constr<Data>).fields).toEqual([
      "deadbeef",
    ]);
  });

  it("enforces exact canonical WithdrawalValidity shape (pisCanonicalWithdrawalValidity) and maps tampered leaves to ''", () => {
    for (const tag of [0, 1, 3, 4, 5, 6, 7]) {
      expect(isCanonicalWithdrawalValidityData(new Constr(tag, []))).toBe(true);
      expect(isCanonicalWithdrawalValidityData(new Constr(tag, [1n]))).toBe(
        false,
      );
    }
    expect(isCanonicalWithdrawalValidityData(new Constr(2, [h32(0x11)]))).toBe(
      true,
    );
    expect(isCanonicalWithdrawalValidityData(new Constr(2, []))).toBe(false);
    expect(
      isCanonicalWithdrawalValidityData(new Constr(2, ["11".repeat(31)])),
    ).toBe(false);
    expect(
      isCanonicalWithdrawalValidityData(new Constr(2, ["11".repeat(33)])),
    ).toBe(false);
    expect(isCanonicalWithdrawalValidityData(new Constr(2, [42n]))).toBe(false);
    expect(
      isCanonicalWithdrawalValidityData(new Constr(2, [h32(0x11), 0n])),
    ).toBe(false);
    expect(isCanonicalWithdrawalValidityData(new Constr(8, []))).toBe(false);
    expect(isCanonicalWithdrawalValidityData(0n)).toBe(false);

    // Valid canonical WithdrawalInfo (all 8 canonical validities) preserves exact (body, sig) hash.
    expect(
      Effect.runSync(
        withdrawalCommittedContentHashTotalCbor(
          VALUE_AUTHENTIC_WITHDRAWAL_INFO,
        ),
      ),
    ).toBe(HASH_AUTHENTIC_WITHDRAWAL_CONTENT);
    const withSpent32 = aikenSerialisedPlutusDataCborPreservingMapOrder(
      replacePlutusConstrFieldCbor(
        VALUE_AUTHENTIC_WITHDRAWAL_INFO,
        [2],
        Data.to(new Constr(2, [h32(0xee)])),
      ),
    );
    expect(
      Effect.runSync(withdrawalCommittedContentHashTotalCbor(withSpent32)),
    ).toBe(HASH_AUTHENTIC_WITHDRAWAL_CONTENT);
    expect(
      Effect.runSync(
        withdrawalCommittedContentHashFromInlineDataCbor(withSpent32),
      ),
    ).toBe(HASH_AUTHENTIC_WITHDRAWAL_CONTENT);

    // Tampered validity tag=8, wrong-length SpentWithdrawalUtxo, extra field on tag=0,
    // and non-canonical Lucid indefinite-map CBOR all map to "" sentinel.
    const tamperedCases = [
      aikenSerialisedPlutusDataCborPreservingMapOrder(
        replacePlutusConstrFieldCbor(
          VALUE_AUTHENTIC_WITHDRAWAL_INFO,
          [2],
          Data.to(new Constr(8, [])),
        ),
      ),
      aikenSerialisedPlutusDataCborPreservingMapOrder(
        replacePlutusConstrFieldCbor(
          VALUE_AUTHENTIC_WITHDRAWAL_INFO,
          [2],
          Data.to(new Constr(2, ["ab".repeat(31)])),
        ),
      ),
      aikenSerialisedPlutusDataCborPreservingMapOrder(
        replacePlutusConstrFieldCbor(
          VALUE_AUTHENTIC_WITHDRAWAL_INFO,
          [2],
          Data.to(new Constr(0, [1n])),
        ),
      ),
      Data.to(AUTHENTIC_WITHDRAWAL_INFO, WithdrawalInfoType), // indefinite map (non-canonical)
      "deadbeef", // not valid Plutus Data CBOR
    ];
    for (const cbor of tamperedCases) {
      expect(
        Effect.runSync(withdrawalCommittedContentHashTotalCbor(cbor)),
      ).toBe("");
    }
    expect(
      isCanonicalWithdrawalInfoDataShape(Data.from(tamperedCases[0]!)),
    ).toBe(false);
    expect(
      Effect.runSync(
        withdrawalCommittedContentHashFromInlineDataCbor(tamperedCases[0]!),
      ),
    ).toBe("");

    // RefInlineData deposit hash matches serialiseData(valData).
    const sampleDataCbor = Data.to(new Constr(0, [1n, "cafe"]));
    expect(
      Effect.runSync(
        depositCommittedInfoHashFromInlineDataCbor(sampleDataCbor),
      ),
    ).toHaveLength(64);
  });

  it("encodes empty '' sentinel committed hash cleanly across Step-02 and Step-04 mismatch states", () => {
    const depStep02 = Data.to(
      {
        state_queue_policy: h28(0xbb),
        challenged_header_hash: MM_HEADER_HASH,
        header_start_time: HEADER_START_TIME,
        header_end_time: HEADER_END_TIME,
        header_block_time: HEADER_END_TIME,
        committed_deposit_id: AUTHENTIC_WITHDRAWAL_ID,
        committed_deposit_info_hash: "",
      },
      FabricatedDepositStep02State,
    );
    expect(
      Data.from(depStep02, FabricatedDepositStep02State)
        .committed_deposit_info_hash,
    ).toBe("");

    const depStep04 = {
      state_queue_policy: h28(0xbb),
      challenged_header_hash: MM_HEADER_HASH,
      header_start_time: HEADER_START_TIME,
      header_end_time: HEADER_END_TIME,
      committed_deposit_id: AUTHENTIC_WITHDRAWAL_ID,
      fault: {
        MismatchedDepositContent: {
          committed_deposit_info_hash: "",
          authentic_deposit_info_hash: HASH_AUTHENTIC_WITHDRAWAL_CONTENT,
          event_inclusion_time: AUTHENTIC_INCLUSION_TIME,
        },
      },
    };
    expect(isFabricatedDepositFault(depStep04)).toBe(true);
    expect(
      Data.from(
        Data.to(depStep04, FabricatedDepositStep04State),
        FabricatedDepositStep04State,
      ),
    ).toEqual(depStep04);

    const wdrStep02 = Data.to(
      {
        state_queue_policy: h28(0xbb),
        challenged_header_hash: MM_HEADER_HASH,
        header_start_time: HEADER_START_TIME,
        header_end_time: HEADER_END_TIME,
        header_block_time: HEADER_END_TIME,
        committed_withdrawal_id: AUTHENTIC_WITHDRAWAL_ID,
        committed_withdrawal_content_hash: "",
      },
      FabricatedWithdrawalStep02State,
    );
    expect(
      Data.from(wdrStep02, FabricatedWithdrawalStep02State)
        .committed_withdrawal_content_hash,
    ).toBe("");

    const wdrStep04 = {
      state_queue_policy: h28(0xbb),
      challenged_header_hash: MM_HEADER_HASH,
      header_start_time: HEADER_START_TIME,
      header_end_time: HEADER_END_TIME,
      committed_withdrawal_id: AUTHENTIC_WITHDRAWAL_ID,
      fault: {
        MismatchedWithdrawalContent: {
          committed_withdrawal_content_hash: "",
          authentic_withdrawal_content_hash: HASH_AUTHENTIC_WITHDRAWAL_CONTENT,
          event_inclusion_time: AUTHENTIC_INCLUSION_TIME,
        },
      },
    };
    expect(isFabricatedWithdrawalFault(wdrStep04)).toBe(true);
    expect(
      Data.from(
        Data.to(wdrStep04, FabricatedWithdrawalStep04State),
        FabricatedWithdrawalStep04State,
      ),
    ).toEqual(wdrStep04);
  });
});
