import type { L1NodeTransport } from "@al-ft/l1-node-transport";
import {
  decodeLedgerUtxos,
  openSqliteFactStore,
} from "@al-ft/midgard-l1-follower";
import {
  createPendingRead,
  L1FollowerProvider,
} from "@al-ft/midgard-l1-follower/provider";
import {
  encodeSimTx,
  encodeUtxoAnswer,
  SIM_ORIGIN,
  SimChain,
  simStoreOptions,
  type SimTx,
  simTxHash,
  simUniverse,
  type SimUtxo,
} from "@al-ft/midgard-l1-follower/testing";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  type Assets,
  calculateMinLovelaceFromUTxO,
  CML,
  credentialToAddress,
  type UTxO,
} from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  planNextSettlementAction,
  type ReadyWithdrawalCandidate,
} from "../src/services/settlement.planner.js";
import { countOwnInFlightSettlementTxs } from "../src/services/settlement.scheduler.js";
import { MAX_IN_FLIGHT_SETTLEMENT_TXS } from "../src/services/settlement.types.js";

const COINS_PER_BYTE = 4_310n;
const TEST_RESERVE_ADDR = credentialToAddress("Preprod", {
  type: "Script",
  hash: "ab".repeat(28),
});

const mkReserve = (index: number, assets: Assets): UTxO => ({
  txHash: "aa".repeat(32),
  outputIndex: index,
  address: TEST_RESERVE_ADDR,
  assets,
});

const makeDistinctTokens = (
  prefixHex: string,
  count: number,
  lovelace: bigint,
  startIdx = 0,
): Assets => {
  const assets: Record<string, bigint> = { lovelace };
  for (let i = startIdx; i < startIdx + count; i += 1) {
    const policy = `${prefixHex}${i.toString(16).padStart(56 - prefixHex.length, "0")}`;
    assets[`${policy}aa`] = 10n;
  }
  return assets as Assets;
};

const mkWithdrawal = (
  index: number,
  deficit: Assets,
): ReadyWithdrawalCandidate => ({
  withdrawal: {
    assetName: index.toString(16).padStart(64, "0"),
    utxo: {
      txHash: "bb".repeat(32),
      outputIndex: index,
      address: TEST_RESERVE_ADDR,
      assets: { lovelace: 2_000_000n },
    },
    facts: { inclusion_time: BigInt(index) * 1_000n },
  } as unknown as SDKUsers.WithdrawalUTxO,
  kind: "direct_payout",
  blockProof: {
    withdrawalsRoot: "00".repeat(32),
    forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    pathBits: 0n,
    siblings: [],
    prefixPeaks: [],
    tailBag: SDK.MMR_EMPTY_ROOT,
  },
  membershipProof: {
    domain: SDK.ROOT_DOMAINS.withdrawals,
    root: "00".repeat(32),
    phas_root: "00".repeat(32),
    count: 1n,
    key: "00",
    value: "00",
    proof: [],
  },
  deficit,
});

const sumAssets = (items: readonly Assets[]): Assets =>
  items.reduce<Assets>((acc, item) => SDKUsers.addAssets(acc, item), {});

describe("settlement adversarial regressions (F1, F2, F6, C1)", () => {
  it("F1: planReserveConsolidation never compacts above 2,400 B and avoids compact/split oscillation", () => {
    const denseA = makeDistinctTokens("11", 40, 6_010_000n, 0);
    const denseB = makeDistinctTokens("22", 40, 6_020_000n, 0);
    expect(SDKUsers.reserveValueCborBytes(denseA)).toBeGreaterThan(1_250);
    expect(SDKUsers.reserveValueCborBytes(denseA)).toBeLessThanOrEqual(2_400);
    expect(SDKUsers.reserveValueCborBytes(denseB)).toBeGreaterThan(1_250);
    expect(SDKUsers.reserveValueCborBytes(denseB)).toBeLessThanOrEqual(2_400);
    expect(
      SDKUsers.reserveValueCborBytes(SDKUsers.addAssets(denseA, denseB)),
    ).toBeGreaterThan(2_400);

    // 13 x 10 ADA honest reserve UTxOs + two ~1,370 B dense UTxOs A and B (smallest lovelace).
    const reserveUtxos: UTxO[] = [
      mkReserve(0, denseA),
      mkReserve(1, denseB),
      ...Array.from({ length: 13 }, (_, i) =>
        mkReserve(i + 2, { lovelace: 10_000_000n }),
      ),
    ];
    const plan = SDKUsers.planReserveConsolidation(
      reserveUtxos,
      COINS_PER_BYTE,
    );
    expect(plan).toBeDefined();
    expect(plan!.kind).toBe("compact");
    expect(
      SDKUsers.reserveValueCborBytes(plan!.outputs[0]!),
    ).toBeLessThanOrEqual(SDK.RESERVE_OVERPACKED_SPLIT_THRESHOLD_BYTES);
    // Must compact A + the 13 pure-ADA UTxOs without pulling in B (no >2,400 B output).
    expect(plan!.inputs.length).toBe(14);

    // If all reserve UTxOs are pairwise >2,400 B, return undefined instead of oscillating.
    const pairwiseFull = [mkReserve(0, denseA), mkReserve(1, denseB)];
    expect(
      SDKUsers.planReserveConsolidation(pairwiseFull, COINS_PER_BYTE),
    ).toBeUndefined();

    // If index 0 sits at the cap and cannot merge with anything, skip it and compact later UTxOs.
    const nearCap = makeDistinctTokens("33", 68, 9_500_000n, 0);
    expect(SDKUsers.reserveValueCborBytes(nearCap)).toBeLessThanOrEqual(2_400);
    const otherDenseA = makeDistinctTokens("44", 10, 10_000_000n, 0);
    const otherDenseB = makeDistinctTokens("55", 10, 10_100_000n, 0);
    const skipSeedPlan = SDKUsers.planReserveConsolidation(
      [
        mkReserve(0, nearCap),
        mkReserve(1, otherDenseA),
        mkReserve(2, otherDenseB),
      ],
      COINS_PER_BYTE,
    );
    expect(skipSeedPlan?.kind).toBe("compact");
    expect(skipSeedPlan!.inputs.map((u) => u.outputIndex)).toEqual([1, 2]);
    expect(
      SDKUsers.reserveValueCborBytes(skipSeedPlan!.outputs[0]!),
    ).toBeLessThanOrEqual(SDK.RESERVE_OVERPACKED_SPLIT_THRESHOLD_BYTES);

    // 2-key funding score prefers clean high-coverage UTxO over junk-laden 1-unit dust UTxOs.
    const tokenT = `${"ef".repeat(28)}01`;
    const honest = mkReserve(90, { lovelace: 3_000_000n, [tokenT]: 1_000n });
    const junkDust = Array.from({ length: 14 }, (_, i) =>
      mkReserve(i + 10, {
        ...makeDistinctTokens((0x10 + i).toString(16), 40, 11_000_000n),
        [tokenT]: 1n,
      }),
    );
    const sel = SDKUsers.selectReserveFundingInputs(
      [...junkDust, honest],
      { lovelace: 2_000_000n, [tokenT]: 100n },
      COINS_PER_BYTE,
    );
    expect(sel.ok).toBe(true);
    if (sel.ok) expect(sel.inputs).toEqual([honest]);
  });

  it("F2: selectReserveFundingInputs splits multi-asset change across <= in_count outputs under 2,400 B", () => {
    const u1 = mkReserve(0, makeDistinctTokens("a1", 64, 12_000_000n, 0));
    const u2 = mkReserve(1, makeDistinctTokens("a2", 64, 12_000_000n, 0));
    const u3 = mkReserve(2, makeDistinctTokens("a3", 64, 12_000_000n, 0));
    for (const u of [u1, u2, u3]) {
      expect(SDKUsers.reserveValueCborBytes(u.assets)).toBeGreaterThan(2_000);
      expect(SDKUsers.reserveValueCborBytes(u.assets)).toBeLessThanOrEqual(
        2_400,
      );
    }

    const tok1 = Object.keys(u1.assets).find((k) => k !== "lovelace")!;
    const tok2 = Object.keys(u2.assets).find((k) => k !== "lovelace")!;
    const tok3 = Object.keys(u3.assets).find((k) => k !== "lovelace")!;
    const deficit: Assets = {
      lovelace: 5_000_000n,
      [tok1]: 1n,
      [tok2]: 1n,
      [tok3]: 1n,
    };

    const selection = SDKUsers.selectReserveFundingInputs(
      [u1, u2, u3],
      deficit,
      COINS_PER_BYTE,
    );
    expect(selection.ok).toBe(true);
    if (!selection.ok) return;
    expect(selection.inputs).toHaveLength(3);
    expect(selection.changeOutputs.length).toBeGreaterThanOrEqual(2);
    expect(selection.changeOutputs.length).toBeLessThanOrEqual(
      selection.inputs.length,
    );
    for (const out of selection.changeOutputs) {
      expect(SDKUsers.reserveValueCborBytes(out)).toBeLessThanOrEqual(
        SDK.RESERVE_OVERPACKED_SPLIT_THRESHOLD_BYTES,
      );
      const minAda = calculateMinLovelaceFromUTxO(COINS_PER_BYTE, {
        txHash: "00".repeat(32),
        outputIndex: 0,
        address: TEST_RESERVE_ADDR,
        assets: out,
      });
      expect(out.lovelace ?? 0n).toBeGreaterThanOrEqual(minAda);
    }
    const expectedTotal = SDKUsers.addAssets(
      SDKUsers.subtractAssets(
        sumAssets([u1.assets, u2.assets, u3.assets]),
        deficit,
      ),
      { lovelace: selection.topUpLovelace },
    );
    expect(
      SDKUsers.assetsEqual(sumAssets(selection.changeOutputs), expectedTotal),
    ).toBe(true);
  });

  it("F6: planNextSettlementAction prioritizes compacting reserve UTxOs holding fragmented withdrawal tokens", () => {
    const targetToken = `${"cd".repeat(28)}aa`;
    const reserveUtxos: UTxO[] = [
      // 20 tiny unrelated ADA dust UTxOs (1.5 ADA each)
      ...Array.from({ length: 20 }, (_, i) =>
        mkReserve(i, { lovelace: 1_500_000n }),
      ),
      // 25 reserve UTxOs (> 24 max inputs) holding the fragmented target token (5 ADA each)
      ...Array.from({ length: 25 }, (_, i) =>
        mkReserve(20 + i, { lovelace: 5_000_000n, [targetToken]: 10n }),
      ),
    ];
    const action = planNextSettlementAction({
      readyWithdrawals: [mkWithdrawal(1, { [targetToken]: 250n })],
      liveReadyDeposits: [],
      reserveUtxos,
      coinsPerUtxoByte: COINS_PER_BYTE,
    });
    expect(action.kind).toBe("consolidate_reserve");
    if (action.kind !== "consolidate_reserve") return;
    // All 25 target-token UTxOs must be placed first in the compaction batch.
    const firstTwentyFive = action.inputs.slice(0, 25);
    expect(
      firstTwentyFive.every((u) => (u.assets[targetToken] ?? 0n) === 10n),
    ).toBe(true);
  });

  it("C1: caps in-flight mempool chaining at MAX_IN_FLIGHT_SETTLEMENT_TXS = 4 despite 4 third-party dust txs to ownAddr", async () => {
    const ownKey = CML.PrivateKey.generate_ed25519();
    const attackerKey = CML.PrivateKey.generate_ed25519();
    const ownCmlAddr = CML.BaseAddress.new(
      0,
      CML.Credential.new_pub_key(ownKey.to_public().hash()),
      CML.Credential.new_pub_key(ownKey.to_public().hash()),
    ).to_address();
    const ownAddrBytes = Buffer.from(ownCmlAddr.to_raw_bytes());
    const ownAddr = ownCmlAddr.to_bech32();
    const signSimTx = (tx: SimTx, signer: CML.PrivateKey): Uint8Array => {
      const cml = CML.Transaction.from_cbor_bytes(encodeSimTx(tx));
      const ws = CML.TransactionWitnessSet.new();
      const list = CML.VkeywitnessList.new();
      list.add(
        CML.Vkeywitness.new(signer.to_public(), signer.sign(simTxHash(tx))),
      );
      ws.set_vkeywitnesses(list);
      return CML.Transaction.new(
        cml.body(),
        ws,
        cml.is_valid(),
        cml.auxiliary_data(),
      ).to_cbor_bytes();
    };
    const U = simUniverse();
    const seed: SimUtxo = {
      outRef: { txHash: Buffer.alloc(32, 0x01), index: 0 },
      output: { address: ownAddrBytes, lovelace: 50_000_000n },
    };
    const baseOpts = simStoreOptions([], 3, "sqlite");
    const store = openSqliteFactStore({
      ...baseOpts,
      trackedSet: {
        ...baseOpts.trackedSet,
        addresses: new Set([
          ...baseOpts.trackedSet.addresses,
          ownAddrBytes.toString("hex"),
        ]),
      },
      path: ":memory:",
    });
    expect((await store.start()).kind).toBe("ready");
    expect((await store.initialize(SIM_ORIGIN)).kind).toBe("initialized");
    await store.insertSeedOutputs(
      SIM_ORIGIN.point,
      decodeLedgerUtxos(encodeUtxoAnswer([seed])).map(({ outRef, output }) => ({
        outRef,
        output,
      })),
    );
    const chain = new SimChain(U, SIM_ORIGIN, store.trackedSet(), [seed]);
    const spamTxs = Array.from({ length: 4 }, (_, i) =>
      signSimTx(
        {
          inputs: [{ txHash: Buffer.alloc(32, 0x80 + i), index: 0 }],
          outputs: [{ address: ownAddrBytes, lovelace: 1_500_000n }],
          nonce: chain.nonce(),
        },
        attackerKey,
      ),
    );
    const ownMempool: Uint8Array[] = [];
    const pendingRead = createPendingRead({
      store,
      node: { mempoolTxs: async () => [...spamTxs, ...ownMempool] },
      nodeTip: async () => ({
        slot: chain.tip.point.slot,
        hash: chain.tip.point.hash.toString("hex"),
      }),
    });
    const provider = new L1FollowerProvider({
      store,
      transport: {
        withLedgerState: async (
          _at: unknown,
          use: (session: { query: () => Promise<Uint8Array> }) => unknown,
        ) => await use({ query: async () => encodeUtxoAnswer([]) }),
      } as unknown as L1NodeTransport,
      pending: pendingRead.latest,
    });

    let prevOutRef = seed.outRef;
    for (let i = 1; i <= MAX_IN_FLIGHT_SETTLEMENT_TXS; i += 1) {
      const tx: SimTx = {
        inputs: [prevOutRef],
        outputs: [
          {
            address: ownAddrBytes,
            lovelace: 50_000_000n - BigInt(i) * 1_000_000n,
          },
        ],
        nonce: chain.nonce(),
      };
      const txHash = simTxHash(tx);
      ownMempool.push(signSimTx(tx, ownKey));
      const at = await pendingRead.atTip();
      const visible = await provider.getUtxos(ownAddr);
      expect(visible.some((u) => u.txHash === txHash.toString("hex"))).toBe(
        true,
      );
      expect(countOwnInFlightSettlementTxs(at.pending, ownAddr)).toBe(i);
      prevOutRef = { txHash, index: 0 };
    }

    ownMempool.length = 0;
    const afterEvict = await pendingRead.atTip();
    expect(countOwnInFlightSettlementTxs(afterEvict.pending, ownAddr)).toBe(0);
    await store.close();
  });
});
