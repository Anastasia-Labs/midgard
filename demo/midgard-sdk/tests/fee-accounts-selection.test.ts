import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import type { Assets, LucidEvolution, UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  encodeFeeAccountNodeDatum,
  FEE_ACCOUNTS_ROOT_ASSET_NAME,
  feeAccountAssetName,
  type FeeAccountNode,
  findFeeAccountInsertAnchor,
  findFeeAccountRemoveAnchor,
  isValidFeeAccountInsertAnchor,
  requireOperatorFeeAccountNode,
  resolveMergeFeeCreditPlan,
} from "../src/fee-accounts.js";
import {
  buildClaimL2FeesTxProgram,
  selectReserveInputsForL2FeeClaim,
} from "../src/fee-accounts-transactions.js";
import { encodeLinkedListNodeView } from "../src/linked-list.js";
import { subtractAssets } from "../src/reserve-payout/assets.js";
import {
  partitionReserveChangeOutputs,
  RESERVE_DIRECT_WITHDRAWAL_MAX_INPUTS,
  sumUtxoAssets,
} from "../src/reserve-payout/reserve-inputs.js";

const RESERVE_COINS_PER_UTXO_BYTE = BigInt(
  MIDGARD_CONSENSUS_LIMITS.coinsPerUtxoByte,
);
const RESERVE_ADDR =
  "addr_test1wqag3rt979nep9g2wtdwu8mr4gz6m4kjdpp5zp705km8wys6t2kla";
const OTHER_ADDR =
  "addr_test1vz2fxv2umyhttkxyxp8x0dlpdt3k6cwng5pxj3jhsydzerspjrlsz";
const TOKEN_POLICY = "aa".repeat(28);
const FEE_POLICY = "bb".repeat(28);

const makeReserveUtxo = (
  index: number,
  assets: Assets,
  overrides: Partial<UTxO> = {},
): UTxO => ({
  txHash: index.toString(16).padStart(64, "0"),
  outputIndex: index,
  address: RESERVE_ADDR,
  assets,
  ...overrides,
});

const manyTokens = (prefix: number, count: number): Assets => {
  const assets: Record<string, bigint> = {};
  for (let i = 0; i < count; i += 1) {
    const policy = `${prefix.toString(16).padStart(2, "0")}${i.toString(16).padStart(54, "0")}`;
    assets[`${policy}01`] = 10n;
  }
  return assets as Assets;
};

const makeRootNode = (nextKey: string | null): FeeAccountNode => {
  const next =
    nextKey === null ? ("Empty" as const) : { Key: { key: nextKey } };
  const datum = { key: "Empty" as const, next, data: "" };
  return {
    utxo: {
      txHash: "11".repeat(32),
      outputIndex: 0,
      address: OTHER_ADDR,
      assets: {
        lovelace: 2_000_000n,
        [`${FEE_POLICY}${FEE_ACCOUNTS_ROOT_ASSET_NAME}`]: 1n,
      },
      datum: encodeLinkedListNodeView(datum),
    },
    datum,
    assetName: FEE_ACCOUNTS_ROOT_ASSET_NAME,
    feeAccount: null,
  };
};

const makeOperatorNode = (
  key: string,
  nextKey: string | null,
  accrued: bigint,
  index: number,
): FeeAccountNode => {
  const next =
    nextKey === null ? ("Empty" as const) : { Key: { key: nextKey } };
  const datum = {
    key: { Key: { key } },
    next,
    data: "",
  };
  return {
    utxo: {
      txHash: "22".repeat(32),
      outputIndex: index,
      address: OTHER_ADDR,
      assets: {
        lovelace: 2_000_000n,
        [`${FEE_POLICY}${feeAccountAssetName(key)}`]: 1n,
      },
      datum: encodeFeeAccountNodeDatum(key, next, accrued),
    },
    datum,
    assetName: feeAccountAssetName(key),
    feeAccount: { accrued_lovelace: accrued },
  };
};

describe("selectReserveInputsForL2FeeClaim", () => {
  it("allows an exact ADA-only drain with zero reserve change outputs", () => {
    const u0 = makeReserveUtxo(0, { lovelace: 5_000_000n });
    const selected = selectReserveInputsForL2FeeClaim(
      [u0],
      RESERVE_ADDR,
      5_000_000n,
    );
    expect(selected).toEqual([u0]);
  });

  it("refuses claiming when remaining ADA on a token UTxO cannot cover min-UTxO (no silent operator donation)", () => {
    const tokenUtxo = makeReserveUtxo(0, {
      lovelace: 5_000_000n,
      [`${TOKEN_POLICY}01`]: 100n,
    });
    expect(
      selectReserveInputsForL2FeeClaim([tokenUtxo], RESERVE_ADDR, 5_000_000n),
    ).toBeNull();
  });

  it("refuses claiming when ADA-only reserve change would fall below Cardano min-UTxO", () => {
    const u0 = makeReserveUtxo(0, { lovelace: 5_500_000n });
    expect(
      selectReserveInputsForL2FeeClaim([u0], RESERVE_ADDR, 5_000_000n),
    ).toBeNull();
  });

  it("pulls an extra clean reserve UTxO to self-fund dust change with zero top-up", () => {
    const u0 = makeReserveUtxo(0, { lovelace: 5_500_000n });
    const u1 = makeReserveUtxo(1, { lovelace: 2_000_000n });
    const selected = selectReserveInputsForL2FeeClaim(
      [u0, u1],
      RESERVE_ADDR,
      5_000_000n,
    );
    expect(selected).not.toBeNull();
    expect(selected!.length).toBe(2);
    const rawChange = subtractAssets(sumUtxoAssets(selected!), {
      lovelace: 5_000_000n,
    });
    const partitioned = partitionReserveChangeOutputs(
      rawChange,
      selected!.length,
      RESERVE_ADDR,
      RESERVE_COINS_PER_UTXO_BYTE,
    );
    expect(partitioned.topUpLovelace).toBe(0n);
  });

  it("refuses multi-asset UTxOs whose exact min-UTxO exceeds remaining reserve ADA", () => {
    const u0 = makeReserveUtxo(0, {
      lovelace: 4_000_000n,
      ...manyTokens(1, 35),
    });
    const u1 = makeReserveUtxo(1, {
      lovelace: 4_000_000n,
      ...manyTokens(2, 35),
    });
    expect(
      selectReserveInputsForL2FeeClaim([u0, u1], RESERVE_ADDR, 5_000_000n),
    ).toBeNull();
  });

  it("supports multi-output reserve change partitioning when combining two packed multi-asset UTxOs", () => {
    const u0 = makeReserveUtxo(0, {
      lovelace: 35_000_000n,
      ...manyTokens(1, 50),
    });
    const u1 = makeReserveUtxo(1, {
      lovelace: 35_000_000n,
      ...manyTokens(2, 50),
    });
    const selected = selectReserveInputsForL2FeeClaim(
      [u0, u1],
      RESERVE_ADDR,
      40_000_000n,
    );
    expect(selected).not.toBeNull();
    expect(selected!.length).toBe(2);
    const rawChange = subtractAssets(sumUtxoAssets(selected!), {
      lovelace: 40_000_000n,
    });
    const partitioned = partitionReserveChangeOutputs(
      rawChange,
      selected!.length,
      RESERVE_ADDR,
      RESERVE_COINS_PER_UTXO_BYTE,
    );
    expect(partitioned.topUpLovelace).toBe(0n);
    expect(partitioned.outputs.length).toBe(2);
  });

  it("enforces RESERVE_DIRECT_WITHDRAWAL_MAX_INPUTS and ignores polluted UTxOs", () => {
    const fragmented = Array.from(
      { length: RESERVE_DIRECT_WITHDRAWAL_MAX_INPUTS + 1 },
      (_, idx) => makeReserveUtxo(idx, { lovelace: 1_000_000n }),
    );
    expect(
      selectReserveInputsForL2FeeClaim(
        fragmented,
        RESERVE_ADDR,
        BigInt(RESERVE_DIRECT_WITHDRAWAL_MAX_INPUTS + 1) * 1_000_000n,
      ),
    ).toBeNull();

    const polluted = [
      makeReserveUtxo(0, { lovelace: 50_000_000n }, { datum: "d87980" }),
      makeReserveUtxo(
        1,
        { lovelace: 50_000_000n },
        { datumHash: "aa".repeat(32) },
      ),
      makeReserveUtxo(
        2,
        { lovelace: 50_000_000n },
        { scriptRef: { type: "PlutusV3", script: "00" } },
      ),
      makeReserveUtxo(3, { lovelace: 50_000_000n }, { address: OTHER_ADDR }),
    ];
    expect(
      selectReserveInputsForL2FeeClaim(polluted, RESERVE_ADDR, 5_000_000n),
    ).toBeNull();
  });

  it("prefers pure-ADA UTxOs over larger multi-asset UTxOs so native tokens stay untouched", () => {
    const tokenHeavy = makeReserveUtxo(0, {
      lovelace: 10_000_000n,
      ...manyTokens(1, 40),
    });
    const pureA = makeReserveUtxo(1, { lovelace: 6_000_000n });
    const pureB = makeReserveUtxo(2, { lovelace: 6_000_000n });
    const selected = selectReserveInputsForL2FeeClaim(
      [tokenHeavy, pureA, pureB],
      RESERVE_ADDR,
      10_000_000n,
      RESERVE_COINS_PER_UTXO_BYTE,
      { maxInputs: 2 },
    );
    expect(selected).toEqual([pureA, pureB]);
  });

  it("picks an exact-drain pure-ADA UTxO in one input even when a slightly larger UTxO exists", () => {
    const slightlyLarger = makeReserveUtxo(0, { lovelace: 5_500_000n });
    const exact = makeReserveUtxo(1, { lovelace: 5_000_000n });
    expect(
      selectReserveInputsForL2FeeClaim(
        [slightlyLarger, exact],
        RESERVE_ADDR,
        5_000_000n,
      ),
    ).toEqual([exact]);
  });

  it("ranks multi-asset fallback candidates by net withdrawable ADA surplus rather than raw lovelace", () => {
    const lockedHeavy = makeReserveUtxo(0, {
      lovelace: 10_000_000n,
      ...manyTokens(1, 50),
    });
    const highSurplusA = makeReserveUtxo(1, {
      lovelace: 7_000_000n,
      [`${TOKEN_POLICY}01`]: 1n,
    });
    const highSurplusB = makeReserveUtxo(2, {
      lovelace: 7_000_000n,
      [`${TOKEN_POLICY}02`]: 1n,
    });
    const selected = selectReserveInputsForL2FeeClaim(
      [lockedHeavy, highSurplusA, highSurplusB],
      RESERVE_ADDR,
      10_000_000n,
      RESERVE_COINS_PER_UTXO_BYTE,
      { maxInputs: 2 },
    );
    expect(selected).toEqual([highSurplusA, highSurplusB]);
  });

  it("returns null for non-positive claimedAmount", () => {
    const u0 = makeReserveUtxo(0, { lovelace: 5_000_000n });
    expect(selectReserveInputsForL2FeeClaim([u0], RESERVE_ADDR, 0n)).toBeNull();
    expect(
      selectReserveInputsForL2FeeClaim([u0], RESERVE_ADDR, -1n),
    ).toBeNull();
  });

  it("refuses ClaimL2Fees when payoutAddress output would fall below Cardano min-UTxO", () => {
    const operator = "33".repeat(28);
    const dustNode = makeOperatorNode(operator, null, 500_000n, 1);
    const fakeLucid = {
      config: () => ({
        network: "Custom",
        protocolParameters: { coinsPerUtxoByte: RESERVE_COINS_PER_UTXO_BYTE },
      }),
    } as unknown as LucidEvolution;
    const contracts = {
      hubOracle: {} as never,
      feeAccounts: {} as never,
      reserve: { spendingScriptAddress: RESERVE_ADDR } as never,
    };
    expect(() =>
      Effect.runSync(
        buildClaimL2FeesTxProgram({
          lucid: fakeLucid,
          contracts,
          operatorKeyHash: operator,
          feeAccountNode: dustNode,
          reserveInputs: [makeReserveUtxo(0, { lovelace: 5_000_000n })],
          hubOracleRefInput: makeReserveUtxo(9, { lovelace: 2_000_000n }),
          payoutAddress: OTHER_ADDR,
        }),
      ),
    ).toThrow(/below Cardano min-UTxO for a dedicated payoutAddress/u);
  });
});

describe("fee-accounts ascending linked-list helpers", () => {
  const opA = "11".repeat(28);
  const opB = "33".repeat(28);
  const opC = "55".repeat(28);
  const opD = "77".repeat(28);
  const opE = "99".repeat(28);

  const root = makeRootNode(opB);
  const nodeB = makeOperatorNode(opB, opD, 1_000_000n, 1);
  const nodeD = makeOperatorNode(opD, null, 0n, 2);
  const list = [nodeD, root, nodeB];

  it("locates insertion anchors before head, between nodes, and after tail", () => {
    expect(findFeeAccountInsertAnchor(list, opA)).toBe(root);
    expect(findFeeAccountInsertAnchor(list, opC)).toBe(nodeB);
    expect(findFeeAccountInsertAnchor(list, opE)).toBe(nodeD);
    expect(isValidFeeAccountInsertAnchor(root, opC)).toBe(false);
    expect(isValidFeeAccountInsertAnchor(nodeB, opC)).toBe(true);
  });

  it("resolves credit-existing vs create-and-credit and remove anchors", () => {
    expect(Effect.runSync(resolveMergeFeeCreditPlan(list, opB))).toEqual({
      kind: "credit-existing",
      feeAccountNode: nodeB,
    });
    expect(Effect.runSync(resolveMergeFeeCreditPlan(list, opC))).toEqual({
      kind: "create-and-credit",
      anchorNode: nodeB,
    });
    expect(findFeeAccountRemoveAnchor(list, opB)).toBe(root);
    expect(findFeeAccountRemoveAnchor(list, opD)).toBe(nodeB);
    expect(findFeeAccountRemoveAnchor(list, opA)).toBeUndefined();
  });

  it("validates operator node ownership and rejects root or foreign nodes", () => {
    expect(
      Effect.runSync(requireOperatorFeeAccountNode(nodeB, opB.toUpperCase())),
    ).toEqual({ operator: opB, feeAccount: { accrued_lovelace: 1_000_000n } });
    expect(() =>
      Effect.runSync(requireOperatorFeeAccountNode(root, opB)),
    ).toThrow(/does not belong to operator/u);
    expect(() =>
      Effect.runSync(requireOperatorFeeAccountNode(nodeD, opB)),
    ).toThrow(/does not belong to operator/u);
  });
});
