import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  encodeStateQueueYieldRedeemer,
  PRODUCER_MERGE_PRIORITY_DURATION_MS,
  SlashingApproach,
  StateQueueRedeemer,
  StateQueueSpendRedeemer,
} from "../src/index.js";
import { roundTrip } from "./state-queue.build-test-contracts.js";
import { outputReference } from "./state-queue.state-queue-operator-funding-inputs.js";

describe("state-queue ABI", () => {
  it("pins PRODUCER_MERGE_PRIORITY_DURATION_MS to Aiken's five-minute priority window", () => {
    expect(PRODUCER_MERGE_PRIORITY_DURATION_MS).toBe(300_000n);
  });

  it("encodes YieldStateQueueV1 as the canonical fieldless constructor", () => {
    expect(encodeStateQueueYieldRedeemer()).toBe("d87980");
  });

  it("uses the exact sole L04 InitV1 and MergeToConfirmedStateV1 language", () => {
    const init = { InitV1: { output_index: 2n } } as const;
    const initCbor = Data.to(init, StateQueueRedeemer);
    expect(initCbor).toBe("d8799f02ff");
    expect(roundTrip(init, StateQueueRedeemer)).toEqual(init);

    const proofMerge: StateQueueRedeemer = {
      MergeToConfirmedStateV1: {
        yield_to_ref_input_index: 0n,
        header_node_key: "11".repeat(28),
        confirmed_state_input_outref: outputReference,
        confirmed_state_output_index: 0n,
        mmr_append_witness: {
          carry_peaks: ["21".repeat(32)],
          tail_bag: "00".repeat(32),
        },
      },
    };
    const mergeCbor = Data.to(proofMerge, StateQueueRedeemer);
    expect(mergeCbor).toBe(
      "d87e9f00581c11111111111111111111111111111111111111111111111111111111d8799f5820444444444444444444444444444444444444444444444444444444444444444400ff00d8799fd8799f9f58202121212121212121212121212121212121212121212121212121212121212121ff58200000000000000000000000000000000000000000000000000000000000000000ffffff",
    );
    expect(roundTrip(proofMerge, StateQueueRedeemer)).toEqual(proofMerge);
    expect(initCbor.startsWith("d8799f")).toBe(true);
    expect(mergeCbor.startsWith("d87e9f")).toBe(true);
    expect(() =>
      Data.to({ InitV2: { output_index: 2n } } as never, StateQueueRedeemer),
    ).toThrow();
    expect(() =>
      Data.to(
        {
          MergeToConfirmedStateV2: proofMerge.MergeToConfirmedStateV1,
        } as never,
        StateQueueRedeemer,
      ),
    ).toThrow();
    expect(() => Data.from("d87f80", StateQueueRedeemer)).toThrow();
  });

  it("round-trips CommitBlockHeader and RemoveFraudulentBlockHeader", () => {
    expect(
      roundTrip(
        {
          CommitBlockHeader: {
            yield_to_ref_input_index: 0n,
            new_block_output_index: 1n,
            continued_latest_block_output_index: 2n,
            operator: "11".repeat(28),
            scheduler_ref_input_index: 3n,
            active_operators_input_index: 4n,
            active_operators_redeemer_index: 5n,
          },
        },
        StateQueueRedeemer,
      ),
    ).toMatchObject({
      CommitBlockHeader: { active_operators_redeemer_index: 5n },
    });
    expect(roundTrip("LinkedListMutation", StateQueueSpendRedeemer)).toBe(
      "LinkedListMutation",
    );

    const removeRedeemer = {
      RemoveFraudulentBlockHeader: {
        yield_to_ref_input_index: 0n,
        fraudulent_operator: "22".repeat(28),
        fraudulent_blocks_header_hash: "33".repeat(28),
        slashing_approach: {
          OperatorAlreadySlashed: {
            active_operators_element_ref_input_index: 0n,
            retired_operators_element_ref_input_index: 1n,
          },
        },
        fraud_proof_ref_input_index: 3n,
        block_removal_approach: {
          RemoveLastFraudulentBlock: {
            anchor_element_input_outref: outputReference,
            anchor_element_output_index: 5n,
          },
        },
      },
    };
    expect(roundTrip(removeRedeemer, StateQueueRedeemer)).toEqual(
      removeRedeemer,
    );

    expect(
      roundTrip(
        {
          RemoveFraudulentBlockHeader: {
            ...removeRedeemer.RemoveFraudulentBlockHeader,
            slashing_approach: {
              SlashActiveOperator: {
                active_operators_redeemer_index: 6n,
              },
            },
            block_removal_approach: {
              RemoveFraudulentBlocksLink: {
                fraudulent_node_input_outref: outputReference,
                fraudulent_node_output_index: 7n,
              },
            },
          },
        },
        StateQueueRedeemer,
      ),
    ).toMatchObject({
      RemoveFraudulentBlockHeader: {
        slashing_approach: {
          SlashActiveOperator: {
            active_operators_redeemer_index: 6n,
          },
        },
      },
    });

    // D3: a bond-consuming slash names no reward output; the validator finds
    // the one output to the fraud prover itself.
    const retiredSlash = {
      RemoveFraudulentBlockHeader: {
        ...removeRedeemer.RemoveFraudulentBlockHeader,
        slashing_approach: {
          SlashRetiredOperator: {
            retired_operators_redeemer_index: 9n,
          },
        },
      },
    };
    expect(roundTrip(retiredSlash, StateQueueRedeemer)).toEqual(retiredSlash);
  });

  it("encodes the validation-trace descendant exemption as fieldless constructor 3", () => {
    expect(
      Data.to("DescendantOfValidationTraceConviction", SlashingApproach),
    ).toBe("d87c80");
    const exemptLink = {
      RemoveFraudulentBlockHeader: {
        yield_to_ref_input_index: 0n,
        fraudulent_operator: "22".repeat(28),
        fraudulent_blocks_header_hash: "33".repeat(28),
        slashing_approach: "DescendantOfValidationTraceConviction",
        fraud_proof_ref_input_index: 3n,
        block_removal_approach: {
          RemoveFraudulentBlocksLink: {
            fraudulent_node_input_outref: outputReference,
            fraudulent_node_output_index: 7n,
          },
        },
      },
    } as const;
    expect(roundTrip(exemptLink, StateQueueRedeemer)).toEqual(exemptLink);
    // The earlier constructors keep their indices.
    expect(
      Data.to(
        {
          OperatorAlreadySlashed: {
            active_operators_element_ref_input_index: 0n,
            retired_operators_element_ref_input_index: 1n,
          },
        },
        SlashingApproach,
      ),
    ).toBe("d87b9f0001ff");
    expect(() => Data.from("d87d80", SlashingApproach)).toThrow();
  });

  it("encodes RecordCompletedFraud with its optional proof reference input", () => {
    const record = (index: bigint | null) =>
      ({
        RecordCompletedFraud: {
          state_queue_input_index: 1n,
          state_queue_output_index: 2n,
          fraud_proof_asset_name: "ab".repeat(32),
          m_fraud_proof_ref_input_index: index,
        },
      }) as const;
    const prefix = "d87b9f01025820" + "ab".repeat(32);
    expect(Data.to(record(null), StateQueueSpendRedeemer)).toBe(
      prefix + "d87a80ff",
    );
    expect(Data.to(record(5n), StateQueueSpendRedeemer)).toBe(
      prefix + "d8799f05ff" + "ff",
    );
    expect(roundTrip(record(null), StateQueueSpendRedeemer)).toEqual(
      record(null),
    );
    expect(roundTrip(record(5n), StateQueueSpendRedeemer)).toEqual(record(5n));
    // The three-field shape without the option is not a valid redeemer.
    expect(() => Data.from(prefix + "ff", StateQueueSpendRedeemer)).toThrow();
  });
});
