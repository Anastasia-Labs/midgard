import { mkdtempSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { resolveProverSigner } from "@al-ft/midgard-fault-proofs/runtime";
import { describe, expect, it } from "vitest";

import { initialFundingOutputs } from "../src/devnet-stack/funding.js";
import {
  FUNDING_POLICY,
  ROLE_COLLATERAL_LOVELACE,
  roleBudgetLovelace,
  roleFeeRunwayLovelace,
  totalRoleFundingLovelace,
} from "../src/devnet-stack/funding-budget.js";
import {
  loadIdentities,
  WALLET_ROLES,
  walletInfos,
} from "../src/devnet-stack/identities.js";
import { makeLayout } from "../src/devnet-stack/layout.js";

describe("devnet genesis fee runway", () => {
  it("funds every role with planned fee runway and separate collateral", () => {
    const wallets = Object.fromEntries(
      WALLET_ROLES.map((role) => [role, { address: `address_${role}` }]),
    ) as Parameters<typeof initialFundingOutputs>[0];
    const args = initialFundingOutputs(wallets, "1 token");
    const outputs = args.filter((_, index) => index % 2 === 1);
    let funded = 0n;
    for (const role of WALLET_ROLES) {
      const amounts = outputs
        .filter((output) => output.startsWith(`${wallets[role].address}+`))
        .map((output) => BigInt(output.split("+")[1]!));
      expect(amounts).toContain(50_000_000n);
      const budget =
        amounts.reduce((sum, value) => sum + value, 0n) -
        ROLE_COLLATERAL_LOVELACE;
      expect(budget).toBe(roleBudgetLovelace(role));
      expect(budget).toBeGreaterThanOrEqual(roleFeeRunwayLovelace(role));
      funded += budget + ROLE_COLLATERAL_LOVELACE;
    }
    expect(funded).toBe(totalRoleFundingLovelace());
  });

  it("funds the watcher's wallets at the addresses the watcher signs from", () => {
    const dir = mkdtempSync(join(tmpdir(), "devnet-funding-"));
    const identities = loadIdentities(makeLayout(dir));
    rmSync(dir, { recursive: true });
    const wallets = walletInfos(identities);
    const outputs = initialFundingOutputs(wallets, "1 token");
    for (const role of ["watcherProver", "watcherAvailability"] as const) {
      // The watcher resolves its prover and availability signers this way.
      const { address } = resolveProverSigner(
        { network: "Custom", walletSeedPhrase: identities.seeds[role] },
        {},
      );
      expect(wallets[role].address).toBe(address);
      expect(
        outputs.filter((output) => output.startsWith(`${address}+`)),
      ).toHaveLength(2);
    }
  });

  it("reserves pure ADA collateral above 150 percent of the planning fee", () => {
    expect(ROLE_COLLATERAL_LOVELACE).toBeGreaterThanOrEqual(
      (BigInt(FUNDING_POLICY.planningFeeLovelace) * 150n) / 100n,
    );
  });

  it("keeps the role outputs safely inside the genesis UTxO allocation", () => {
    const spendable =
      BigInt(FUNDING_POLICY.totalSupplyLovelace) -
      BigInt(FUNDING_POLICY.delegatedSupplyLovelace);
    expect(totalRoleFundingLovelace() + 1_000_000_000n).toBeLessThan(spendable);
    expect(BigInt(FUNDING_POLICY.totalSupplyLovelace)).toBeLessThan(
      45_000_000_000_000_000n,
    );
    const generator = readFileSync(
      new URL("../devnet/isolated-chain/scripts/generate.sh", import.meta.url),
      "utf8",
    );
    expect(generator).toContain("funding-policy.json");
    expect(generator).toContain(
      '--total-supply "$total_supply" --delegated-supply "$delegated_supply"',
    );
  });
});
