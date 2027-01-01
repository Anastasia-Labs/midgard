import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";
import { describe, expect, it } from "vitest";

import { planFaultProofFieldOpening } from "../src/field-opening.plan-fault-proof-field-opening.js";
import {
  detectInputSetUniquenessForcedAcceptanceReplay,
  detectInputSetUniquenessForcedReplay,
  INPUT_SET_UNIQUENESS_FORCED_ACCEPTANCE_VIOLATION_ID,
} from "../src/input-set-uniqueness/replay.js";
import {
  advanceInputSetUniqueScan,
  bindForcedDuplicateInput,
  INPUT_SET_UNIQUENESS_SCAN_BATCH,
  inputSetPairItemsAreDistinct,
  inputSetsAreStrictlyIncreasingAndDisjoint,
  inputSetUniquenessCheckpoint,
  selectInputSetUniquenessStep04Route,
} from "../src/input-set-uniqueness/wrongful-rejection.js";
import {
  buildInputSetUniquenessFixture,
  isuItemCbor,
  isuOutRef,
} from "./support/input-set-uniqueness-emulator.build-input-set-uniqueness-fixture.js";

const reason = {
  DuplicateInput: {
    first_field_index: 0n,
    first_item_index: 0n,
    second_field_index: 1n,
    second_item_index: 0n,
  },
} as const;
const subject = forcedVerdictSubject({
  transactionId: "aa".repeat(32),
  sourceKey: { transactionId: "bb".repeat(32), outputIndex: 0n },
  rejectionReason: reason,
});

describe("input-set-uniqueness wrongful-rejection rules", () => {
  it("accepts strictly ascending disjoint spend and reference sets, including interleaved order", () => {
    const a = isuItemCbor(isuOutRef("11", 0));
    const b = isuItemCbor(isuOutRef("22", 0));
    const c = isuItemCbor(isuOutRef("33", 0));
    expect(
      inputSetsAreStrictlyIncreasingAndDisjoint({
        spendInputItemCbors: [a, b],
        referenceInputItemCbors: [c],
      }),
    ).toBe(true);
    expect(
      inputSetsAreStrictlyIncreasingAndDisjoint({
        spendInputItemCbors: [b],
        referenceInputItemCbors: [a],
      }),
    ).toBe(true);
    expect(
      inputSetsAreStrictlyIncreasingAndDisjoint({
        spendInputItemCbors: [a, c],
        referenceInputItemCbors: [b],
      }),
    ).toBe(true);
  });

  it("rejects intra-list duplicates, cross-set overlap, and descending order within a list", () => {
    const low = isuItemCbor(isuOutRef("11", 0));
    const high = isuItemCbor(isuOutRef("22", 0));
    expect(
      inputSetsAreStrictlyIncreasingAndDisjoint({
        spendInputItemCbors: [low, low],
        referenceInputItemCbors: [],
      }),
    ).toBe(false);
    expect(
      inputSetsAreStrictlyIncreasingAndDisjoint({
        spendInputItemCbors: [low],
        referenceInputItemCbors: [low],
      }),
    ).toBe(false);
    expect(
      inputSetsAreStrictlyIncreasingAndDisjoint({
        spendInputItemCbors: [high, low],
        referenceInputItemCbors: [],
      }),
    ).toBe(false);
    expect(
      inputSetsAreStrictlyIncreasingAndDisjoint({
        spendInputItemCbors: [],
        referenceInputItemCbors: [high, low],
      }),
    ).toBe(false);
  });

  it("advances interleaved 40+40 input sets across multi-hop two-pointer batches and rejects duplicates", () => {
    const items = Array.from({ length: 80 }, (_, index) =>
      isuItemCbor({
        tx_id: index.toString(16).padStart(64, "0"),
        output_index: 0n,
      }),
    );
    const spend = items.filter((_, index) => index % 2 === 0);
    const reference = items.filter((_, index) => index % 2 === 1);
    expect(
      inputSetsAreStrictlyIncreasingAndDisjoint({
        spendInputItemCbors: spend,
        referenceInputItemCbors: reference,
      }),
    ).toBe(true);
    let spendCursor = 0n;
    let referenceCursor = 0n;
    let previousItem = "";
    const hops: Array<readonly [bigint, bigint]> = [];
    while (
      spendCursor < BigInt(spend.length) ||
      referenceCursor < BigInt(reference.length)
    ) {
      const stepped = advanceInputSetUniqueScan({
        spendInputItemCbors: spend,
        referenceInputItemCbors: reference,
        spendCursor,
        referenceCursor,
        previousItem,
      });
      expect(stepped.advancedCount).toBeGreaterThan(0);
      expect(stepped.advancedCount).toBeLessThanOrEqual(
        INPUT_SET_UNIQUENESS_SCAN_BATCH,
      );
      spendCursor = stepped.spendCursor;
      referenceCursor = stepped.referenceCursor;
      previousItem = stepped.previousItem;
      hops.push([spendCursor, referenceCursor]);
    }
    expect(hops).toStrictEqual([
      [16n, 16n],
      [32n, 32n],
      [40n, 40n],
    ]);
    expect(previousItem).toBe(items.at(-1));
    expect(() =>
      advanceInputSetUniqueScan({
        spendInputItemCbors: [items[0]!, items[2]!],
        referenceInputItemCbors: [items[1]!, items[2]!],
        spendCursor: 0n,
        referenceCursor: 0n,
        previousItem: "",
      }),
    ).toThrow(/overlap/);
  });

  it("rejects malformed items instead of accepting an incomplete universe", () => {
    expect(() =>
      inputSetsAreStrictlyIncreasingAndDisjoint({
        spendInputItemCbors: ["80"],
        referenceInputItemCbors: [],
      }),
    ).toThrow(/canonical 38-byte out-ref/);
  });

  it("binds the complete authenticated forced reason and all positions", () => {
    expect(bindForcedDuplicateInput(subject)).toStrictEqual({
      subject,
      ...reason.DuplicateInput,
    });
    expect(() =>
      bindForcedDuplicateInput(acceptedVerdictSubject("aa".repeat(32))),
    ).toThrow(/forced subject/);
  });

  it("checkpoints every resume coordinate and successor script", () => {
    const bound = bindForcedDuplicateInput(subject);
    const base = {
      bound,
      spendCount: 1n,
      referenceCount: 1n,
      spendCursor: 1n,
      referenceCursor: 0n,
      previousItem: isuItemCbor(isuOutRef("11", 0)),
      nextExpectedScriptHash: "cc".repeat(28),
    };
    const checkpoint = inputSetUniquenessCheckpoint(base);
    expect(checkpoint).toMatch(/^[0-9a-f]{64}$/u);
    expect(inputSetUniquenessCheckpoint({ ...base, spendCursor: 0n })).not.toBe(
      checkpoint,
    );
    expect(
      inputSetUniquenessCheckpoint({ ...base, referenceCursor: 1n }),
    ).not.toBe(checkpoint);
    expect(
      inputSetUniquenessCheckpoint({
        ...base,
        nextExpectedScriptHash: "dd".repeat(28),
      }),
    ).not.toBe(checkpoint);
  });

  it("derives the contradiction from an authenticated forced leaf, including interleaved spend/reference order", async () => {
    for (const [spendInputs, referenceInputs] of [
      [[isuOutRef("11", 0)], [isuOutRef("22", 0)]],
      [[isuOutRef("22", 0)], [isuOutRef("11", 0)]],
    ] as const) {
      const fixture = await buildInputSetUniquenessFixture({
        spendInputs,
        referenceInputs,
        validity: "TxIsInvalid",
      });
      const detections = detectInputSetUniquenessForcedReplay({
        headerHash: "ee".repeat(28),
        reconstruction: {
          forcedTransactions: [
            {
              key: { transactionId: "bb".repeat(32), outputIndex: 0n },
              value: {
                tx_id: fixture.nativeTxId,
                submitted_source: fixture.forcedSource,
                verdict: { ForcedTxInvalid: { reason } },
              },
              fullTransactionCbor: fixture.forcedFullTransactionCbor,
            },
          ],
        },
      } as never);
      expect(detections).toHaveLength(1);
      expect(detections[0]!.spendInputItemCbors).toStrictEqual(
        fixture.spendInputItemCbors,
      );
      expect(detections[0]!.referenceInputItemCbors).toStrictEqual(
        fixture.referenceInputItemCbors,
      );
    }
  });

  it("refuses the first reference-input field above the consensus byte bound", async () => {
    const references = Array.from({ length: 820 }, (_, index) =>
      isuOutRef("aa", index),
    );
    const fixture = await buildInputSetUniquenessFixture({
      spendInputs: [isuOutRef("00", 0)],
      referenceInputs: references,
      validity: "TxIsInvalid",
    });
    expect(() =>
      planFaultProofFieldOpening({
        anchorSourceKind: 0n,
        fieldIndex: 1,
        anchorTxId: fixture.nativeTxId,
        nativeTxCompactCbor: fixture.nativeTxCompactCbor,
        itemCbors: fixture.referenceInputItemCbors.map((item) =>
          Buffer.from(item, "hex"),
        ),
        owner: "11".repeat(28),
        label: "input-set-uniqueness adjacent over-bound",
      }),
    ).toThrow(/32,?768|aggregate (field )?bound/i);
  });

  it("classifies ItemDistinct pairs and selects the shortest step-04 route", () => {
    const a = isuItemCbor(isuOutRef("11", 0));
    const b = isuItemCbor(isuOutRef("22", 0));
    const c = isuItemCbor(isuOutRef("33", 0));
    const makeBound = (f1: bigint, i1: bigint, f2: bigint, i2: bigint) =>
      bindForcedDuplicateInput(
        forcedVerdictSubject({
          transactionId: "aa".repeat(32),
          sourceKey: { transactionId: "bb".repeat(32), outputIndex: 0n },
          rejectionReason: {
            DuplicateInput: {
              first_field_index: f1,
              first_item_index: i1,
              second_field_index: f2,
              second_item_index: i2,
            },
          },
        }),
      );

    // Unordered spend list [c, a] accused at (0,0) vs (0,1) -> distinct!
    const unorderedBound = makeBound(0n, 0n, 0n, 1n);
    expect(
      inputSetPairItemsAreDistinct({
        bound: unorderedBound,
        spendInputItemCbors: [c, a],
        referenceInputItemCbors: [b],
      }),
    ).toBe(true);
    // Reversed cross-field (1,0) vs (0,0) with distinct items -> distinct!
    expect(
      inputSetPairItemsAreDistinct({
        bound: makeBound(1n, 0n, 0n, 0n),
        spendInputItemCbors: [a],
        referenceInputItemCbors: [b],
      }),
    ).toBe(true);
    // Genuine duplicate -> false!
    expect(
      inputSetPairItemsAreDistinct({
        bound: makeBound(0n, 0n, 1n, 0n),
        spendInputItemCbors: [a],
        referenceInputItemCbors: [a],
      }),
    ).toBe(false);
    // Same coordinate or out of range -> false!
    expect(
      inputSetPairItemsAreDistinct({
        bound: makeBound(0n, 0n, 0n, 0n),
        spendInputItemCbors: [a, b],
        referenceInputItemCbors: [],
      }),
    ).toBe(false);
    expect(
      inputSetPairItemsAreDistinct({
        bound: makeBound(0n, 0n, 1n, 5n),
        spendInputItemCbors: [a],
        referenceInputItemCbors: [b],
      }),
    ).toBe(false);

    const baseState = {
      bound: unorderedBound,
      spend_count: 2n,
      reference_count: 1n,
      spend_cursor: 0n,
      reference_cursor: 0n,
      previous_item: "",
      next_expected_script_hash: "cc".repeat(28),
      checkpoint_hash: "dd".repeat(32),
    };
    expect(
      selectInputSetUniquenessStep04Route({
        state: baseState,
        spendInputItemCbors: [c, a],
        referenceInputItemCbors: [b],
      }),
    ).toBe("itemDistinct");
    expect(
      selectInputSetUniquenessStep04Route({
        state: { ...baseState, bound: makeBound(0n, 0n, 1n, 5n) },
        spendInputItemCbors: [c, a],
        referenceInputItemCbors: [b],
      }),
    ).toBe("finalize");
    expect(
      selectInputSetUniquenessStep04Route({
        state: { ...baseState, spend_cursor: 2n, reference_cursor: 1n },
        spendInputItemCbors: [a, c],
        referenceInputItemCbors: [b],
      }),
    ).toBe("finalize");
  });

  it("detects unordered ItemDistinct forced rejections and ForcedTxValid duplicates on replay", async () => {
    const unorderedFixture = await buildInputSetUniquenessFixture({
      spendInputs: [isuOutRef("33", 0), isuOutRef("11", 0)],
      referenceInputs: [isuOutRef("55", 0)],
      validity: "TxIsInvalid",
    });
    const unorderedDetections = detectInputSetUniquenessForcedReplay({
      headerHash: "ee".repeat(28),
      reconstruction: {
        forcedTransactions: [
          {
            key: { transactionId: "bb".repeat(32), outputIndex: 0n },
            value: {
              tx_id: unorderedFixture.nativeTxId,
              submitted_source: unorderedFixture.forcedSource,
              verdict: {
                ForcedTxInvalid: {
                  reason: {
                    DuplicateInput: {
                      first_field_index: 0n,
                      first_item_index: 0n,
                      second_field_index: 0n,
                      second_item_index: 1n,
                    },
                  },
                },
              },
            },
            fullTransactionCbor: unorderedFixture.forcedFullTransactionCbor,
          },
        ],
      },
    } as never);
    expect(unorderedDetections).toHaveLength(1);

    const dupForcedFixture = await buildInputSetUniquenessFixture({
      spendInputs: [isuOutRef("11", 0), isuOutRef("22", 0), isuOutRef("11", 0)],
      referenceInputs: [isuOutRef("33", 0)],
      validity: "TxIsInvalid",
    });
    const honestForcedFixture = await buildInputSetUniquenessFixture({
      spendInputs: [isuOutRef("11", 0)],
      referenceInputs: [isuOutRef("22", 0)],
      validity: "TxIsInvalid",
    });
    const acceptedDetections = detectInputSetUniquenessForcedAcceptanceReplay({
      headerHash: "ee".repeat(28),
      reconstruction: {
        forcedTransactions: [
          {
            key: { transactionId: "ab".repeat(32), outputIndex: 0n },
            value: {
              tx_id: dupForcedFixture.nativeTxId,
              submitted_source: dupForcedFixture.forcedSource,
              verdict: "ForcedTxValid",
            },
            fullTransactionCbor: dupForcedFixture.forcedFullTransactionCbor,
          },
          {
            key: { transactionId: "cd".repeat(32), outputIndex: 1n },
            value: {
              tx_id: honestForcedFixture.nativeTxId,
              submitted_source: honestForcedFixture.forcedSource,
              verdict: "ForcedTxValid",
            },
            fullTransactionCbor: honestForcedFixture.forcedFullTransactionCbor,
          },
        ],
      },
    } as never);
    expect(acceptedDetections).toHaveLength(1);
    expect(acceptedDetections[0]).toMatchObject({
      violationId: INPUT_SET_UNIQUENESS_FORCED_ACCEPTANCE_VIOLATION_ID,
      transactionId: dupForcedFixture.nativeTxId,
      claim: { kind: "duplicateSpendInputs", firstIndex: 0n, secondIndex: 2n },
      nativeTxCompactCbor: dupForcedFixture.forcedSource.compact_cbor,
    });
  });
});
