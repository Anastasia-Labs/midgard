import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  credentialToAddress,
  Data,
  Emulator,
  generateEmulatorAccount,
  Lucid as makeLucid,
  scriptHashToCredential,
  toUnit,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { measureTxBudget } from "../src/services/settlement.read.js";
import {
  SETTLEMENT_TX_MEM_LIMIT,
  SETTLEMENT_TX_SIZE_LIMIT_BYTES,
} from "../src/services/settlement.types.js";
import { loadRealMidgardContractsForTest } from "./helpers/real-midgard-contracts.js";
import { makeReserveLifecycleBuilderFixture } from "./reserve-payout-builders.make-reserve-lifecycle-builder-fixture.js";
import {
  makeSeededScriptAccount,
  registerZeroRewardScript,
} from "./reserve-payout-builders.make-reserve-payout-builder-fixture.js";
import { EMULATOR_PROTOCOL_PARAMETERS } from "./reserve-payout-builders.submit-with-wallet.js";

describe("ConsolidateReserve worst-case Plutus V3 ExUnits budgets (F5)", () => {
  it("stays well under 13.2M mem basis and 16.5M/10B/16KB Cardano limits for 35 multi-asset inputs", async () => {
    const runCase = async (
      count: number,
      tokensPerInput: number,
      distinctPolicies: boolean,
    ) => {
      const operator = generateEmulatorAccount({ lovelace: 30_000_000_000n });
      const contracts = await loadRealMidgardContractsForTest({
        txHash: "00".repeat(32),
        outputIndex: 0,
      });
      const hubUnit = toUnit(
        contracts.hubOracle.policyId,
        SDK.HUB_ORACLE_ASSET_NAME,
      );
      const hubDatum = await Effect.runPromise(
        SDK.makeHubOracleDatum(contracts),
      );
      const hubOracleAddress = credentialToAddress(
        "Custom",
        scriptHashToCredential(contracts.hubOracle.policyId),
      );
      const reserveSeeds = [];
      const combined: Record<string, bigint> = { lovelace: 0n };
      for (let i = 0; i < count; i += 1) {
        const assets: Record<string, bigint> = { lovelace: 5_000_000n };
        combined.lovelace = (combined.lovelace ?? 0n) + 5_000_000n;
        for (let t = 0; t < tokensPerInput; t += 1) {
          const idx = i * tokensPerInput + t;
          const policy = distinctPolicies
            ? idx.toString(16).padStart(56, "a")
            : "aa".repeat(28);
          const unit = `${policy}${idx.toString(16).padStart(8, "0")}`;
          assets[unit] = 10n;
          combined[unit] = (combined[unit] ?? 0n) + 10n;
        }
        reserveSeeds.push(
          makeSeededScriptAccount({
            address: contracts.reserve.spendingScriptAddress,
            assets,
          }),
        );
      }
      const emulator = new Emulator(
        [
          operator,
          makeSeededScriptAccount({
            address: operator.address,
            assets: { lovelace: 10_000_000n },
          }),
          makeSeededScriptAccount({
            address: operator.address,
            assets: { lovelace: 3_000_000n },
            scriptRef: contracts.reserve.spendingScript,
          }),
          makeSeededScriptAccount({
            address: operator.address,
            assets: { lovelace: 3_000_000n },
            scriptRef: contracts.reserve.withdrawalScript,
          }),
          makeSeededScriptAccount({
            address: hubOracleAddress,
            assets: { lovelace: 3_000_000n, [hubUnit]: 1n },
            inlineDatum: Data.to(hubDatum, SDK.HubOracleDatum),
          }),
          ...reserveSeeds,
        ],
        EMULATOR_PROTOCOL_PARAMETERS,
      );
      registerZeroRewardScript(emulator, contracts.reserve.withdrawalScript);
      const lucid = await makeLucid(emulator, "Custom");
      lucid.selectWallet.fromSeed(operator.seedPhrase);
      const hubOracleRefInput = (await lucid.utxosAt(hubOracleAddress)).find(
        (u) => (u.assets[hubUnit] ?? 0n) === 1n,
      )!;
      const reserveInputs = await lucid.utxosAt(
        contracts.reserve.spendingScriptAddress,
      );
      const refUtxos = await lucid.utxosAt(operator.address);
      const built = await Effect.runPromise(
        SDKUsers.buildConsolidateReserveTxProgram(lucid, contracts, {
          hubOracleRefInput,
          feeInput: refUtxos.find((u) => u.assets.lovelace === 10_000_000n)!,
          reserveInputs,
          reserveOutputs: [combined],
          referenceScripts: {
            reserveSpending: refUtxos.find(
              (u) =>
                u.scriptRef?.script === contracts.reserve.spendingScript.script,
            )!,
            reserveObserver: refUtxos.find(
              (u) =>
                u.scriptRef?.script ===
                contracts.reserve.withdrawalScript.script,
            )!,
          },
        }),
      );
      const metrics = measureTxBudget(built.tx);
      const signed = await built.tx.sign.withWallet().complete();
      expect(await lucid.awaitTx(await signed.submit())).toBe(true);
      return {
        ...metrics,
        valueCborBytes: SDKUsers.reserveValueCborBytes(combined),
      };
    };

    const ada35 = await runCase(35, 0, false);
    const multi35Distinct = await runCase(35, 2, true);
    expect(ada35.mem).toBeGreaterThan(0n);
    expect(ada35.cpu).toBeGreaterThan(0n);
    expect(ada35.mem).toBeLessThanOrEqual(13_200_000n);
    expect(ada35.cpu).toBeLessThanOrEqual(8_000_000_000n);
    expect(ada35.bytes).toBeLessThanOrEqual(16_384);
    expect(multi35Distinct.mem).toBeGreaterThan(0n);
    expect(multi35Distinct.cpu).toBeGreaterThan(0n);
    expect(multi35Distinct.mem).toBeLessThanOrEqual(13_200_000n);
    expect(multi35Distinct.cpu).toBeLessThanOrEqual(8_000_000_000n);
    expect(multi35Distinct.bytes).toBeLessThanOrEqual(16_384);
  }, 120_000);

  it("measures real Plutus V3 DirectWithdrawal ExUnits & tx size across 24 and 35 reserve inputs", async () => {
    const measureDirectWithdrawal = async (reserveCount: number) => {
      const f = await makeReserveLifecycleBuilderFixture();
      let fundTx = f.lucid.newTx();
      for (let i = 0; i < reserveCount; i += 1) {
        fundTx = fundTx.pay.ToAddress(f.reserveAddress, {
          lovelace: 2_000_000n,
        });
      }
      const completedFund = await fundTx.complete();
      const signedFund = await completedFund.sign.withWallet().complete();
      expect(await f.lucid.awaitTx(await signedFund.submit())).toBe(true);

      const operatorUtxos = await f.lucid.utxosAt(f.operator.address);
      const historyRetirement = operatorUtxos.find(
        (u) =>
          u.scriptRef?.script ===
          f.history.withdrawal.retirement.withdrawalScript.script,
      )!;
      const reserveInputs = await f.lucid.utxosAt(f.reserveAddress);
      expect(reserveInputs).toHaveLength(reserveCount);
      const totalReserveAda = BigInt(reserveCount) * 2_000_000n;
      const deficitAda = 4_000_000n; // 7 ADA target - 3 ADA locked in withdrawal
      const built = await Effect.runPromise(
        SDKUsers.buildSettleWithdrawalTxProgram(f.lucid, f.contracts, {
          withdrawal: f.withdrawal,
          settlementRefInput: f.settlementRefInput,
          membershipProof: f.withdrawalMembershipProof,
          reserveInputs,
          reserveChangeOutputs: [{ lovelace: totalReserveAda - deficitAda }],
          referenceScripts: { ...f.referenceScripts, historyRetirement },
          nowMs: f.emulator.now(),
        }),
      );
      const metrics = measureTxBudget(built.tx);
      const signed = await built.tx.sign.withWallet().complete();
      expect(await f.lucid.awaitTx(await signed.submit())).toBe(true);
      return metrics;
    };

    for (const count of [SDKUsers.RESERVE_DIRECT_WITHDRAWAL_MAX_INPUTS, 35]) {
      const m = await measureDirectWithdrawal(count);
      expect(m.bytes).toBeLessThanOrEqual(SETTLEMENT_TX_SIZE_LIMIT_BYTES);
      expect(m.mem).toBeLessThanOrEqual(SETTLEMENT_TX_MEM_LIMIT);
      expect(m.cpu).toBeLessThanOrEqual(8_000_000_000n);
    }
  }, 180_000);
});
