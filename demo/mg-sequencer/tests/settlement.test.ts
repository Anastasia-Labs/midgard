import type { PendingTransaction } from "@al-ft/midgard-l1-follower/mempool";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  type Assets,
  CML,
  credentialToAddress,
  generateSeedPhrase,
  type TxSignBuilder,
  type UTxO,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  planNextSettlementAction,
  type ReadyWithdrawalCandidate,
} from "../src/services/settlement.planner.js";
import {
  buildLargestFittingBatch,
  countOwnInFlightSettlementTxs,
  settlementTick,
  type SettlementTickEnv,
} from "../src/services/settlement.scheduler.js";
import {
  SETTLEMENT_MAX_DEPOSITS_PER_BATCH,
  SETTLEMENT_MAX_WITHDRAWALS_PER_BATCH,
  settlementWalletAddress,
} from "../src/services/settlement.types.js";
import { makeTestNodeConfig } from "./helpers/test-node-config.js";
import { makeReserveLifecycleBuilderFixture } from "./reserve-payout-builders.make-reserve-lifecycle-builder-fixture.js";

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

const mkDeposit = (
  index: number,
  originalAssets: Assets,
): SDKUsers.DepositUTxO =>
  ({
    kind: "Deposit",
    assetName: index.toString(16).padStart(64, "0"),
    idCbor: Buffer.from(index.toString(16).padStart(64, "0"), "hex"),
    originalAssets,
    facts: { inclusion_time: BigInt(1_000 + index) },
  }) as unknown as SDKUsers.DepositUTxO;

const plan = (args: Partial<Parameters<typeof planNextSettlementAction>[0]>) =>
  planNextSettlementAction({
    readyWithdrawals: [],
    liveReadyDeposits: [],
    reserveUtxos: [],
    coinsPerUtxoByte: COINS_PER_BYTE,
    ...args,
  });

const mkWithdrawal = (
  index: number,
  options: {
    readonly kind?: "direct_payout" | "refund_invalid";
    readonly deficit?: Assets;
    readonly inclusionTime?: bigint;
  } = {},
): ReadyWithdrawalCandidate => ({
  withdrawal: {
    kind: "Withdrawal",
    assetName: index.toString(16).padStart(64, "b"),
    idCbor: Buffer.from(index.toString(16).padStart(64, "b"), "hex"),
    originalAssets: { lovelace: 2_000_000n },
    facts: { inclusion_time: options.inclusionTime ?? BigInt(2_000 + index) },
  } as unknown as SDKUsers.WithdrawalUTxO,
  kind: options.kind ?? "direct_payout",
  ...(options.kind === "refund_invalid"
    ? { validityOverride: "IncorrectWithdrawalSignature" as const }
    : {}),
  settlementRefInput: mkReserve(999, { lovelace: 2_000_000n }),
  membershipProof: {
    domain: "withdrawals",
    root: "00".repeat(32),
    phas_root: "00".repeat(32),
    count: 1n,
    key: "00",
    value: "00",
    proof: [],
  } as unknown as SDKCore.RawRootMembershipProof,
  deficit: options.deficit ?? { lovelace: 5_000_000n },
});

describe("stateless settlement wallet isolation & planner", () => {
  it("isolates the settlement fee wallet from all existing operational wallets", () => {
    const main = generateSeedPhrase(),
      merge = generateSeedPhrase(),
      refs = generateSeedPhrase(),
      settlement = generateSeedPhrase();
    const config = makeTestNodeConfig({
      NETWORK: "Preprod",
      L1_OPERATOR_SEED_PHRASE: main,
      L1_OPERATOR_SEED_PHRASE_FOR_MERGE_TX: merge,
      L1_REFERENCE_SCRIPT_SEED_PHRASE: refs,
      L1_SETTLEMENT_SEED_PHRASE: settlement,
    });
    expect(settlementWalletAddress(config)).toBe(
      walletFromSeed(settlement, { network: "Preprod" }).address,
    );
    for (const seed of [main, merge, refs])
      expect(() =>
        settlementWalletAddress({ ...config, L1_SETTLEMENT_SEED_PHRASE: seed }),
      ).toThrow("distinct");
    expect(() =>
      settlementWalletAddress({ ...config, L1_SETTLEMENT_SEED_PHRASE: "" }),
    ).toThrow("requires a funded");
  });

  it("prioritizes withdrawals over a 200-deposit griefing flood with zero deposit absorption", () => {
    const spamDeposits = Array.from({ length: 200 }, (_, i) =>
      mkDeposit(i, { lovelace: 2_000_000n }),
    );
    const withdrawals = [
      mkWithdrawal(1, { deficit: { lovelace: 5_000_000n } }),
      mkWithdrawal(2, { kind: "refund_invalid", deficit: {} }),
    ];
    const action = plan({
      readyWithdrawals: withdrawals,
      liveReadyDeposits: spamDeposits,
      reserveUtxos: [mkReserve(0, { lovelace: 20_000_000n })],
    });
    expect(action.kind).toBe("settle_withdrawals");
    if (action.kind !== "settle_withdrawals") return;
    expect(action.items).toHaveLength(2);
    expect(action.items.map((item) => item.kind)).toEqual([
      "direct_payout",
      "refund_invalid",
    ]);
  });

  it("triggers targeted deposit absorption only for deposits carrying the missing asset", () => {
    const tokenUnit = `${"cd".repeat(28)}cafe`;
    const adaOnlyDeposits = Array.from({ length: 50 }, (_, i) =>
      mkDeposit(i, { lovelace: 2_000_000n }),
    );
    const tokenDeposit = mkDeposit(500, {
      lovelace: 2_000_000n,
      [tokenUnit]: 10n,
    });
    const action = plan({
      readyWithdrawals: [
        mkWithdrawal(1, {
          deficit: { lovelace: 1_000_000n, [tokenUnit]: 5n },
        }),
      ],
      liveReadyDeposits: [...adaOnlyDeposits, tokenDeposit],
      reserveUtxos: [mkReserve(0, { lovelace: 50_000_000n })],
    });
    expect(action.kind).toBe("absorb_deposits");
    if (action.kind !== "absorb_deposits") return;
    expect(action.reason).toBe("targeted_for_withdrawal");
    expect(action.deposits).toEqual([tokenDeposit]);
  });

  it("triggers reactive dust compaction when 30x2 ADA fragmented reserve cannot fund in <= 24 inputs", () => {
    const fragmented = Array.from({ length: 30 }, (_, i) =>
      mkReserve(i, { lovelace: 2_000_000n }),
    );
    const action = plan({
      readyWithdrawals: [
        mkWithdrawal(1, { deficit: { lovelace: 52_000_000n } }),
      ],
      reserveUtxos: fragmented,
    });
    expect(action.kind).toBe("consolidate_reserve");
    if (action.kind !== "consolidate_reserve") return;
    expect(action.reason).toBe("dust_compaction");
    expect(action.inputs.length).toBe(30);
    expect(action.outputs).toEqual([{ lovelace: 60_000_000n }]);
  });

  it("caps planned withdrawal and deposit batches at SETTLEMENT_MAX_WITHDRAWALS_PER_BATCH (27) and SETTLEMENT_MAX_DEPOSITS_PER_BATCH (32)", () => {
    const wdAction = plan({
      readyWithdrawals: Array.from({ length: 35 }, (_, i) =>
        mkWithdrawal(i + 1, { deficit: { lovelace: 2_000_000n } }),
      ),
      reserveUtxos: [mkReserve(0, { lovelace: 200_000_000n })],
    });
    expect(SETTLEMENT_MAX_WITHDRAWALS_PER_BATCH).toBe(27);
    expect(wdAction.kind).toBe("settle_withdrawals");
    if (wdAction.kind === "settle_withdrawals")
      expect(wdAction.items).toHaveLength(27);

    const depAction = plan({
      liveReadyDeposits: Array.from({ length: 40 }, (_, i) =>
        mkDeposit(i + 1, { lovelace: 5_000_000n }),
      ),
    });
    expect(SETTLEMENT_MAX_DEPOSITS_PER_BATCH).toBe(32);
    expect(depAction.kind).toBe("absorb_deposits");
    if (depAction.kind === "absorb_deposits")
      expect(depAction.deposits).toHaveLength(32);
  });

  it("binary-searches the exact largest fitting batch (fast path, convergence, and failures)", async () => {
    const probe = async (n: number, maxFit: number, minSize = 1) => {
      const tried: number[] = [];
      const res = await Effect.runPromise(
        Effect.either(
          buildLargestFittingBatch(
            Array.from({ length: n }, (_, i) => i),
            (s) => {
              tried.push(s.length);
              return s.length <= maxFit
                ? Effect.succeed(s.length as unknown as TxSignBuilder)
                : Effect.fail(new Error(`too_big:${s.length}`));
            },
            minSize,
          ),
        ),
      );
      return {
        tried,
        size: res._tag === "Right" ? (res.right as unknown as number) : null,
      };
    };

    expect(await probe(27, 27)).toEqual({ tried: [27], size: 27 });
    expect(await probe(27, 13)).toEqual({
      tried: [27, 13, 20, 16, 14],
      size: 13,
    });
    expect(await probe(32, 25)).toEqual({
      tried: [32, 16, 24, 28, 26, 25],
      size: 25,
    });
    expect((await probe(10, 1, 2)).size).toBeNull();
    expect((await probe(0, 1)).size).toBeNull();
  });

  it("keeps over-packed 1->2 splits strictly reactive (never burns idle fees on attacker junk)", () => {
    const tokenT = `${"fe".repeat(28)}01`;
    const makeOverpacked = (prefix: string, extra: Assets = {}): Assets => {
      const packed: Assets = { lovelace: 20_000_000n, ...extra };
      for (let i = 0; i < 95; i++) {
        packed[`${prefix}${i.toString(16).padStart(54, "1")}aa`] = 1n;
      }
      return packed;
    };
    const attackerJunk = makeOverpacked("aa");
    expect(SDKUsers.reserveValueCborBytes(attackerJunk)).toBeGreaterThan(2_400);

    // Idle planner must NOT burn fees splitting an attacker-sent >2,400 B junk UTxO.
    expect(plan({ reserveUtxos: [mkReserve(0, attackerJunk)] })).toEqual({
      kind: "idle",
    });

    // Reactive: 25 overpacked UTxOs (> 24 max inputs) holding a needed token trigger 1->2 split on one carrying tokenT.
    const overpackedNeeded = Array.from({ length: 25 }, (_, i) =>
      mkReserve(
        i + 1,
        makeOverpacked((0x10 + i).toString(16), { [tokenT]: 10n }),
      ),
    );
    const reactive = plan({
      readyWithdrawals: [mkWithdrawal(1, { deficit: { [tokenT]: 250n } })],
      reserveUtxos: [mkReserve(0, attackerJunk), ...overpackedNeeded],
    });
    expect(reactive.kind).toBe("consolidate_reserve");
    if (reactive.kind !== "consolidate_reserve") return;
    expect(reactive.reason).toBe("overpacked_split");
    expect(reactive.inputs).toHaveLength(1);
    expect(reactive.inputs[0]!.assets[tokenT]).toBe(10n);
    expect(reactive.outputs).toHaveLength(2);
  });

  it("batches homogeneous deposits cleanly (pure-ADA separate from tokens; prefers clean ADA deposits for targeted ADA deficits)", () => {
    const tokenA = `${"aa".repeat(28)}01`;
    const tokenB = `${"bb".repeat(28)}02`;
    const ada1 = mkDeposit(1, { lovelace: 5_000_000n });
    const ada2 = mkDeposit(2, { lovelace: 4_000_000n });
    const ada3 = mkDeposit(3, { lovelace: 3_000_000n });
    const depA1 = mkDeposit(4, { lovelace: 10_000_000n, [tokenA]: 5n });
    const depA2 = mkDeposit(5, { lovelace: 8_000_000n, [tokenA]: 5n });
    const depB1 = mkDeposit(6, { lovelace: 20_000_000n, [tokenB]: 5n });

    // Idle batch_absorb picks the largest homogeneous group (3 pure-ADA) without mixing token deposits.
    const idleAda = plan({
      liveReadyDeposits: [depB1, depA1, ada2, depA2, ada1, ada3],
    });
    expect(idleAda.kind).toBe("absorb_deposits");
    if (idleAda.kind !== "absorb_deposits") return;
    expect(idleAda.reason).toBe("batch_absorb");
    expect(idleAda.deposits).toEqual([ada1, ada2, ada3]);

    // When only token deposits remain, batches identical tokenA deposits without mixing tokenB.
    const idleTok = plan({ liveReadyDeposits: [depB1, depA2, depA1] });
    expect(idleTok.kind).toBe("absorb_deposits");
    if (idleTok.kind !== "absorb_deposits") return;
    expect(idleTok.deposits).toEqual([depA1, depA2]);

    // Targeted ADA deficit prefers pure-ADA deposits over larger token-heavy ones and stops once covered.
    const targeted = plan({
      readyWithdrawals: [
        mkWithdrawal(1, { deficit: { lovelace: 4_000_000n } }),
      ],
      liveReadyDeposits: [depB1, ada2, ada1],
    });
    expect(targeted.kind).toBe("absorb_deposits");
    if (targeted.kind !== "absorb_deposits") return;
    expect(targeted.reason).toBe("targeted_for_withdrawal");
    expect(targeted.deposits).toEqual([ada1]);
  });

  it("falls back to fundable ready withdrawals instead of head-of-line blocking on an unfunded one", () => {
    const missingToken = `${"ef".repeat(28)}01`;
    const blocked = mkWithdrawal(1, {
      deficit: { [missingToken]: 1n },
      inclusionTime: 1_000n,
    });
    const fundable = mkWithdrawal(2, {
      deficit: { lovelace: 5_000_000n },
      inclusionTime: 2_000n,
    });
    const action = plan({
      readyWithdrawals: [blocked, fundable],
      reserveUtxos: [mkReserve(0, { lovelace: 10_000_000n })],
    });
    expect(action.kind).toBe("settle_withdrawals");
    if (action.kind !== "settle_withdrawals") return;
    expect(action.items).toEqual([fundable]);
  });

  it("counts only settlement-wallet-signed mempool txs and ignores third-party dust paid directly to the settlement wallet", () => {
    const mkSigner = () => {
      const priv = CML.PrivateKey.generate_ed25519();
      const pub = priv.to_public();
      const addr = CML.BaseAddress.new(
        0,
        CML.Credential.new_pub_key(pub.hash()),
        CML.Credential.new_pub_key(pub.hash()),
      )
        .to_address()
        .to_bech32();
      return { priv, addr };
    };
    const own = mkSigner();
    const attacker = mkSigner();
    const makeSignedPending = (
      txHash: string,
      outAddr: string,
      signer: CML.PrivateKey,
      spentRef?: string,
    ): PendingTransaction => {
      const ws = CML.TransactionWitnessSet.new();
      const list = CML.VkeywitnessList.new();
      list.add(
        CML.Vkeywitness.new(
          signer.to_public(),
          signer.sign(Buffer.from(txHash, "hex")),
        ),
      );
      ws.set_vkeywitnesses(list);
      const witnessSetCbor = ws.to_cbor_hex();
      return {
        txHash,
        bodyCbor: "",
        witnessSetCbor,
        spends: spentRef ? [spentRef] : [],
        reads: [],
        validTo: undefined,
        creates: [
          {
            outRef: `${txHash}#0`,
            utxo: {
              txHash,
              outputIndex: 0,
              address: outAddr,
              assets: { lovelace: 5_000_000n },
            },
            raw: {
              outRef: `${txHash}#0`,
              outputCbor: "",
              datumCbor: null,
              referenceScriptCbor: null,
            },
          },
        ],
      };
    };

    const spamToOwnWallet = Array.from({ length: 8 }, (_, i) =>
      makeSignedPending(
        i.toString(16).padStart(64, "1"),
        own.addr,
        attacker.priv,
      ),
    );
    const ownTxs = [
      makeSignedPending("aa".repeat(32), own.addr, own.priv),
      makeSignedPending(
        "bb".repeat(32),
        own.addr,
        own.priv,
        `${"aa".repeat(32)}#0`,
      ),
    ];
    expect(
      countOwnInFlightSettlementTxs([...spamToOwnWallet, ...ownTxs], own.addr),
    ).toBe(2);
    expect(countOwnInFlightSettlementTxs(spamToOwnWallet, own.addr)).toBe(0);
  });
});

describe("stateless settlementTick end-to-end on real contracts & mempool overlay", () => {
  it("runs targeted deposit absorption then 1-tx direct withdrawal settlement with zero SQL settlement state", async () => {
    const f = await makeReserveLifecycleBuilderFixture();
    let depositProofCalls = 0;
    const env: SettlementTickEnv = {
      lucid: f.lucid,
      contracts: f.contracts,
      walletAddress: f.operator.address,
      referenceScriptsAddress: f.referenceScriptsAddress,
      readPendingTxs: async () => [],
      readNowMs: () => Effect.succeed(f.emulator.now()),
      proofs: {
        resolveDepositProof: () => {
          depositProofCalls += 1;
          return Effect.succeed({
            kind: "deposit" as const,
            eventId: f.deposit.idCbor.toString("hex"),
            headerHash: "cc",
            settlementRefInput: f.settlementRefInput,
            settlementDatum: {} as any,
            root: f.depositMembershipProof.root,
            proof: f.depositMembershipProof,
            proofCbor: "",
            status: "consumed" as any,
            entry: {} as any,
          });
        },
        resolveWithdrawalProof: () =>
          Effect.succeed({
            kind: "withdrawal" as const,
            eventId: f.withdrawal.idCbor.toString("hex"),
            headerHash: "cc",
            settlementRefInput: f.settlementRefInput,
            settlementDatum: {} as any,
            root: f.withdrawalMembershipProof.root,
            proof: f.withdrawalMembershipProof,
            proofCbor: "",
            status: "finalized" as any,
            validity: "WithdrawalIsValid" as any,
            entry: {} as any,
          }),
      },
      refCache: {},
      maxInFlight: 1,
    };

    // Tick 1: reserve is empty -> scheduler does targeted deposit absorption.
    const tick1 = await Effect.runPromise(settlementTick(env));
    expect(tick1.submittedTxHashes).toHaveLength(1);
    expect(tick1.lastAction).toBe("absorb_deposits");
    expect(depositProofCalls).toBe(1);
    await f.lucid.awaitTx(tick1.submittedTxHashes[0]!);

    // Tick 2: reserve now holds 8 ADA -> scheduler settles withdrawal atomically in 1 tx.
    const tick2 = await Effect.runPromise(settlementTick(env));
    expect(tick2.submittedTxHashes).toHaveLength(1);
    expect(tick2.lastAction).toBe("settle_withdrawals");
    expect(depositProofCalls).toBe(1);
    await f.lucid.awaitTx(tick2.submittedTxHashes[0]!);

    expect(
      (await f.lucid.utxosAt(f.beneficiary.address)).some(
        (utxo) => utxo.assets.lovelace === 7_000_000n,
      ),
    ).toBe(true);
    expect(
      (await f.lucid.utxosAt(f.reserveAddress)).some(
        (utxo) => utxo.assets.lovelace === 4_000_000n,
      ),
    ).toBe(true);
  }, 120_000);
});
