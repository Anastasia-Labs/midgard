import {
  type Assets,
  calculateMinLovelaceFromUTxO,
  credentialToAddress,
  type UTxO,
} from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  planReserveConsolidation,
  reserveInputShapeRejection,
  reserveValueCborBytes,
  selectReserveFundingInputs,
} from "../src/reserve-payout/reserve-inputs.js";

const COINS_PER_UTXO_BYTE = 4_310n;
const RESERVE_ADDRESS = credentialToAddress("Preprod", {
  type: "Script",
  hash: "ab".repeat(28),
});
const TOKEN = `${"cd".repeat(28)}01`;

const reserveUtxo = (
  txHashByte: string,
  assets: Assets,
  extra: Partial<UTxO> = {},
  outputIndex = 0,
): UTxO => ({
  txHash: txHashByte.repeat(32),
  outputIndex,
  address: RESERVE_ADDRESS,
  assets,
  ...extra,
});

const minChangeLovelace = (assets: Assets): bigint =>
  calculateMinLovelaceFromUTxO(COINS_PER_UTXO_BYTE, reserveUtxo("00", assets));

describe("multi-UTxO reserve funding input selection & consolidation", () => {
  const needed: Assets = { lovelace: 4_000_000n };

  it.each([
    ["an inline datum", { datum: "d87980" }],
    ["a datum hash", { datumHash: "ef".repeat(32) }],
    ["a reference script", { scriptRef: { type: "PlutusV3", script: "5900" } }],
  ] as const)("skips reserve UTxOs carrying %s", (_label, extra) => {
    const planted = reserveUtxo("11", { lovelace: 20_000_000n }, extra);
    expect(reserveInputShapeRejection(planted)).toBeDefined();
    expect(
      selectReserveFundingInputs([planted], needed, COINS_PER_UTXO_BYTE),
    ).toEqual({
      ok: false,
      reason: "insufficient_assets",
      missingAssets: { lovelace: 4_000_000n },
    });
  });

  it("handles dust 0.5 ADA change via extra UTxO or fee-wallet top-up (no min-ADA deadlock)", () => {
    const dust = reserveUtxo("11", { lovelace: 4_500_000n });
    const solo = selectReserveFundingInputs(
      [dust],
      needed,
      COINS_PER_UTXO_BYTE,
    );
    expect(solo.ok).toBe(true);
    if (solo.ok) {
      expect(solo.inputs).toEqual([dust]);
      const expectedMin = minChangeLovelace({ lovelace: 500_000n });
      expect(solo.changeOutputs).toEqual([{ lovelace: expectedMin }]);
      expect(solo.topUpLovelace).toBe(expectedMin - 500_000n);
    }

    // With a second clean ADA UTxO available, adds it instead of requiring top-up.
    const helper = reserveUtxo("22", { lovelace: 3_000_000n });
    const paired = selectReserveFundingInputs(
      [dust, helper],
      needed,
      COINS_PER_UTXO_BYTE,
    );
    expect(paired.ok).toBe(true);
    if (paired.ok) {
      expect(paired.inputs).toEqual([dust, helper]);
      expect(paired.changeOutputs).toEqual([{ lovelace: 3_500_000n }]);
      expect(paired.topUpLovelace).toBe(0n);
    }
  });

  it("selects largest-contributing multi-asset inputs and flags consolidation above 24 inputs", () => {
    const smalls = Array.from({ length: 26 }, (_, i) =>
      reserveUtxo("33", { lovelace: 2_000_000n }, {}, i),
    );
    const fragmented = selectReserveFundingInputs(
      smalls,
      { lovelace: 50_000_000n },
      COINS_PER_UTXO_BYTE,
    );
    expect(fragmented).toEqual({
      ok: false,
      reason: "needs_consolidation",
      availableCount: 26,
      selectedCount: 25,
    });

    const plan = planReserveConsolidation(smalls, COINS_PER_UTXO_BYTE);
    expect(plan?.kind).toBe("compact");
    if (plan?.kind === "compact") {
      expect(plan.inputs).toHaveLength(26);
      expect(plan.outputs).toEqual([{ lovelace: 52_000_000n }]);
      expect(plan.topUpLovelace).toBe(0n);
    }
  });

  it("plans a strict 1 -> 2 split for an over-packed (> 2,400 B) multi-asset reserve UTxO", () => {
    const packedAssets: Record<string, bigint> = { lovelace: 20_000_000n };
    for (let i = 0; i < 200; i++) {
      packedAssets[
        `${"cd".repeat(28)}746f6b656e5f${i.toString(16).padStart(8, "0")}`
      ] = 10n;
    }
    const overpacked = reserveUtxo("44", packedAssets as Assets);
    const inBytes = reserveValueCborBytes(overpacked.assets);
    expect(inBytes).toBeGreaterThan(2_400);
    const plan = planReserveConsolidation([overpacked], COINS_PER_UTXO_BYTE);
    expect(plan?.kind).toBe("split_overpacked");
    if (plan?.kind === "split_overpacked") {
      expect(plan.inputs).toEqual([overpacked]);
      expect(reserveValueCborBytes(plan.outputs[0])).toBeLessThan(inBytes);
      expect(reserveValueCborBytes(plan.outputs[1])).toBeLessThan(inBytes);
    }
  });

  it("prefers token-holding reserve UTxOs when deficit includes native assets", () => {
    const adaOnly = reserveUtxo("11", { lovelace: 50_000_000n });
    const withTok = reserveUtxo("22", { lovelace: 5_000_000n, [TOKEN]: 10n });
    const result = selectReserveFundingInputs(
      [adaOnly, withTok],
      { lovelace: 2_000_000n, [TOKEN]: 6n },
      COINS_PER_UTXO_BYTE,
    );
    expect(result.ok).toBe(true);
    if (result.ok) {
      expect(result.inputs).toEqual([withTok]);
      expect(result.changeOutputs).toEqual([
        { lovelace: 3_000_000n, [TOKEN]: 4n },
      ]);
    }
  });
});
