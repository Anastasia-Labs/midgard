import { computeHash32 } from "@al-ft/midgard-core";
import {
  adjudicateCommittedSourceLeaf,
  compressBlake2b256Blocks,
  DA_HASH_PREIMAGE_MAX_CHUNKS_LEAF_BYTES,
  DA_HASH_PREIMAGE_MAX_VALID_SOURCE_LEAF_BYTES,
  DaHashPreimageStep01OversizedBlake2bDatum,
  DaHashPreimageStep01OversizedBlake2bStepSpendRedeemer,
  DaHashPreimageStep01SpendRedeemer,
  initialBlake2b256ChainingValue,
  selectDaHashPreimageStep01Route,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Constr, Data, type UTxO } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { planDaHashPreimageBlake2bBatch } from "../src/submit-da-hash-preimage-step-01.oversized-blake2b.js";
import {
  encodeDaHashPreimageLeafChunkDatum,
  requirePublishedLeafChunks,
  splitDaHashPreimageLeafChunks,
} from "../src/submit-da-hash-preimage-step-01.oversized-chunks.js";

const h32 = (byte: string): string => byte.repeat(32);
const h28 = (byte: string): string => byte.repeat(28);

describe("da-hash-preimage oversized leaf Arms 1 and 2", () => {
  it("selects Arm 0 for <= 592 B, Arm 1 for 593..60,000 B, and Arm 2 for > 60,000 B", () => {
    expect(selectDaHashPreimageStep01Route(0)).toBe("inline");
    expect(
      selectDaHashPreimageStep01Route(
        DA_HASH_PREIMAGE_MAX_VALID_SOURCE_LEAF_BYTES,
      ),
    ).toBe("inline");
    expect(
      selectDaHashPreimageStep01Route(
        DA_HASH_PREIMAGE_MAX_VALID_SOURCE_LEAF_BYTES + 1,
      ),
    ).toBe("oversizedChunks");
    expect(
      selectDaHashPreimageStep01Route(DA_HASH_PREIMAGE_MAX_CHUNKS_LEAF_BYTES),
    ).toBe("oversizedChunks");
    expect(
      selectDaHashPreimageStep01Route(
        DA_HASH_PREIMAGE_MAX_CHUNKS_LEAF_BYTES + 1,
      ),
    ).toBe("oversizedBlake2b");
  });

  it("adjudicates any leaf > 592 bytes as MalformedSource immediately", () => {
    const oversized = Buffer.alloc(593, 0xaa);
    expect(
      adjudicateCommittedSourceLeaf({
        committedTxId: h32("11"),
        committedLeafValue: oversized,
      }),
    ).toEqual({
      verdict: "MalformedSource",
      embeddedTxId: null,
      derivedTxId: null,
    });
  });

  it("encodes Arm 0, Arm 1, Arm 2 Start, Arm 2 Step, and OversizedBlake2bState with exact Plutarch constructor tags", () => {
    const arm0Cbor = Data.to(
      {
        Continue: [
          {
            NativeTxInclusionArgs: {
              input_index: 0n,
              output_index: 0n,
              hub_ref_input_index: 0n,
              state_queue_node_ref_input_index: 1n,
              native_tx_id: h32("11"),
              l2_transaction_source_cbor: "deadbeef",
              transactions_phas_root: h32("22"),
              tx_membership_proof: [],
            },
          },
        ],
      },
      DaHashPreimageStep01SpendRedeemer,
    );
    const arm0Raw = Data.from(arm0Cbor) as Constr<unknown>;
    expect(arm0Raw.index).toBe(1);
    const arm0Inner = arm0Raw.fields[0] as Constr<unknown>;
    expect(arm0Inner.index).toBe(0);
    expect(arm0Inner.fields).toHaveLength(8);

    const arm1Cbor = Data.to(
      {
        Continue: [
          {
            OversizedLeafChunks: {
              input_index: 0n,
              output_index: 0n,
              hub_ref_input_index: 0n,
              state_queue_node_ref_input_index: 1n,
              native_tx_id: h32("11"),
              value_hash: h32("33"),
              transactions_phas_root: h32("22"),
              membership_by_hash: {
                PublishedChunkMembership: [
                  { ordered_chunk_reference_input_indices: [2n, 3n] },
                ],
              },
              chunk_ref_indices: [4n, 5n],
            },
          },
        ],
      },
      DaHashPreimageStep01SpendRedeemer,
    );
    const arm1Raw = Data.from(arm1Cbor) as Constr<unknown>;
    expect(arm1Raw.index).toBe(1);
    const arm1Inner = arm1Raw.fields[0] as Constr<unknown>;
    expect(arm1Inner.index).toBe(1);
    expect(arm1Inner.fields).toHaveLength(9);

    const arm2StartCbor = Data.to(
      {
        Continue: [
          {
            OversizedLeafBlake2b: {
              input_index: 0n,
              output_index: 0n,
              hub_ref_input_index: 0n,
              state_queue_node_ref_input_index: 1n,
              native_tx_id: h32("11"),
              value_hash: h32("33"),
              transactions_phas_root: h32("22"),
              membership_by_hash: {
                RedeemerCarriedMembership: { membership_proof: [] },
              },
              total_length: 65_536n,
              batch_bytes: "aa".repeat(128),
            },
          },
        ],
      },
      DaHashPreimageStep01SpendRedeemer,
    );
    const arm2StartInner = (Data.from(arm2StartCbor) as Constr<unknown>)
      .fields[0] as Constr<unknown>;
    expect(arm2StartInner.index).toBe(2);
    expect(arm2StartInner.fields).toHaveLength(10);

    const arm2StepCbor = Data.to(
      {
        Continue: [
          {
            input_index: 0n,
            output_index: 0n,
            batch_bytes: "bb".repeat(256),
          },
        ],
      },
      DaHashPreimageStep01OversizedBlake2bStepSpendRedeemer,
    );
    const arm2StepInner = (Data.from(arm2StepCbor) as Constr<unknown>)
      .fields[0] as Constr<unknown>;
    expect(arm2StepInner.index).toBe(2);
    expect(arm2StepInner.fields).toHaveLength(3);

    const stateDatumCbor = Data.to(
      {
        fraud_prover: h28("77"),
        data: {
          value_hash: h32("33"),
          chaining_value: initialBlake2b256ChainingValue().toString("hex"),
          cursor: 128n,
          total_length: 65_536n,
        },
      },
      DaHashPreimageStep01OversizedBlake2bDatum,
    );
    const stateDatumRaw = Data.from(stateDatumCbor) as Constr<unknown>;
    const someState = stateDatumRaw.fields[1] as Constr<unknown>;
    expect(someState.index).toBe(0);
    const innerState = someState.fields[0] as Constr<unknown>;
    expect(innerState.index).toBe(1);
    expect(innerState.fields).toHaveLength(4);
    expect(
      Data.from(stateDatumCbor, DaHashPreimageStep01OversizedBlake2bDatum).data
        ?.cursor,
    ).toBe(128n);
  });

  it("splits and validates raw leaf chunks for Arm 1 up to 60,000 B", () => {
    const leaf = Buffer.alloc(60_000);
    for (let i = 0; i < leaf.length; i += 1) leaf[i] = (i * 37) & 0xff;
    const chunks = splitDaHashPreimageLeafChunks(leaf);
    expect(chunks).toHaveLength(4);
    const utxos = chunks.map(
      (chunk, index): UTxO => ({
        txHash: h32("ab"),
        outputIndex: index,
        assets: { lovelace: 2_000_000n },
        address: "addr_test1",
        datum: encodeDaHashPreimageLeafChunkDatum(chunk),
      }),
    );
    expect(
      requirePublishedLeafChunks({
        leafBytes: leaf,
        publishedLeafChunkUtxos: utxos,
      }),
    ).toHaveLength(4);
    expect(() =>
      requirePublishedLeafChunks({
        leafBytes: leaf,
        publishedLeafChunkUtxos: utxos.slice(0, 3),
      }),
    ).toThrow(/do not match committed leaf/);
  });

  it("streams multi-hop Blake2b-256 batches matching blake2b_256 for both 600 B non-128-aligned and 65,536 B leaves", () => {
    for (const size of [600, 65_536]) {
      const leaf = Buffer.alloc(size);
      for (let i = 0; i < size; i += 1) leaf[i] = (i * 29 + 7) & 0xff;
      const expected = computeHash32(leaf);
      let cv = initialBlake2b256ChainingValue();
      let cursor = 0;
      let digest: Buffer | null = null;
      const batchSize = size === 600 ? 256 : 4_096;
      while (cursor < size) {
        const hop = planDaHashPreimageBlake2bBatch({
          leafBytes: leaf,
          chainingValue: cv,
          cursor,
          batchBytes: batchSize,
        });
        cv = hop.nextChainingValue;
        cursor = hop.nextCursor;
        digest = hop.digest;
      }
      expect(cursor).toBe(size);
      expect(digest?.toString("hex")).toBe(expected.toString("hex"));
    }
    expect(() =>
      compressBlake2b256Blocks({
        chainingValue: initialBlake2b256ChainingValue(),
        cursor: 0,
        totalLength: 600,
        batchBytes: Buffer.alloc(150, 0x11),
      }),
    ).toThrow(/128-byte aligned/);
  });
});
