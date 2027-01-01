import {
  generateSeedPhrase,
  type UTxO,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  DEFAULT_COLLATERAL_LOVELACE,
  parseWalletRoleTargetSpec,
  planWalletFundingOutputs,
} from "../src/commands/wallets-fund.js";

const SEED = generateSeedPhrase();
const WALLET = walletFromSeed(SEED, { network: "Preprod" });

const pureAdaUtxo = (lovelace: bigint, index = 0): UTxO => ({
  txHash: "11".repeat(32),
  outputIndex: index,
  address: WALLET.address,
  assets: { lovelace },
});

describe("wallets:fund spec parsing and deficit/collateral planning", () => {
  it("parses env-backed and bech32 role targets with optional :collateral", () => {
    const fromEnv = parseWalletRoleTargetSpec(
      "operator=OP_SEED:150000000:collateral",
      "Preprod",
      { OP_SEED: SEED },
    );
    expect(fromEnv.role).toBe("operator");
    expect(fromEnv.address).toBe(WALLET.address);
    expect(fromEnv.targetLovelace).toBe(150_000_000n);
    expect(fromEnv.requireCollateral).toBe(true);

    const fromAddr = parseWalletRoleTargetSpec(
      `user=${WALLET.address}:25000000`,
      "Preprod",
      {},
    );
    expect(fromAddr.role).toBe("user");
    expect(fromAddr.address).toBe(WALLET.address);
    expect(fromAddr.requireCollateral).toBe(false);

    expect(() =>
      parseWalletRoleTargetSpec("operator=MISSING_ENV:10000000", "Preprod", {}),
    ).toThrow(/MISSING_ENV/u);
    expect(() => parseWalletRoleTargetSpec("badspec", "Preprod", {})).toThrow(
      /Invalid --role spec/u,
    );
  });

  it("plans collateral split, deficit top-up, and no-op for funded wallets", () => {
    const target = parseWalletRoleTargetSpec(
      `operator=${WALLET.address}:100000000:collateral`,
      "Preprod",
      {},
    );

    // Empty wallet needing collateral + deficit
    const emptyPlan = planWalletFundingOutputs(target, []);
    expect(emptyPlan.needsCollateralSplit).toBe(true);
    expect(emptyPlan.plannedOutputs).toEqual([
      DEFAULT_COLLATERAL_LOVELACE.toString(),
      "95000000",
    ]);

    // Wallet holding enough ADA only in a token-bearing UTxO still gets a pure-ADA collateral UTxO
    const tokenUtxo: UTxO = {
      txHash: "22".repeat(32),
      outputIndex: 0,
      address: WALLET.address,
      assets: { lovelace: 120_000_000n, [`${"aa".repeat(28)}01`]: 1n },
    };
    const tokenOnlyPlan = planWalletFundingOutputs(target, [tokenUtxo]);
    expect(tokenOnlyPlan.hasPureAdaCollateral).toBe(false);
    expect(tokenOnlyPlan.needsCollateralSplit).toBe(true);
    expect(tokenOnlyPlan.plannedOutputs).toEqual([
      DEFAULT_COLLATERAL_LOVELACE.toString(),
    ]);

    // Already funded with pure-ADA collateral -> 0 outputs
    const fundedPlan = planWalletFundingOutputs(target, [
      pureAdaUtxo(100_000_000n),
    ]);
    expect(fundedPlan.hasPureAdaCollateral).toBe(true);
    expect(fundedPlan.plannedOutputs).toEqual([]);

    // Small deficit clamps to 2 ADA min-UTxO floor
    const tinyDeficit = planWalletFundingOutputs(target, [
      pureAdaUtxo(99_500_000n),
    ]);
    expect(tinyDeficit.plannedOutputs).toEqual(["2000000"]);
  });
});
