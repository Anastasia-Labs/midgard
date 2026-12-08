/**
 * Reserve consolidation resolves its reference scripts through their role
 * tokens. Anyone can pay the same script, without the role token, to the
 * reference-script address at a lower outRef; the transaction still
 * references the genuine holder, and with only such UTxOs there the build is
 * refused rather than referencing one.
 */
import "./helpers/follower-emulator-installed.js";

import { compareOutRefs, outRefLabel } from "@al-ft/midgard-core/out-ref";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import {
  credentialToAddress,
  Data,
  Emulator,
  generateEmulatorAccount,
  Lucid as makeLucid,
  type Script,
  scriptHashToCredential,
  toUnit,
  type TxSignBuilder,
  validatorToScriptHash,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { buildConsolidateReserveTxProgram } from "../src/transactions/reserve-payout.js";
import { loadRealMidgardContractsForTest } from "./helpers/real-midgard-contracts.js";
import {
  makeSeededScriptAccount,
  registerZeroRewardScript,
} from "./reserve-payout-builders.make-reserve-payout-builder-fixture.js";
import {
  EMULATOR_PROTOCOL_PARAMETERS,
  findPureAdaUtxo,
  findUtxoWithUnit,
  submitWithWallet,
} from "./reserve-payout-builders.submit-with-wallet.js";

const reserveRoles = ["reserve spending", "reserve observer"] as const;
type ReserveRole = (typeof reserveRoles)[number];

/** A token named like the role under a policy that is not the deployment's
 * reference-script auth policy. */
const FOREIGN_POLICY = "ab".repeat(28);

const makeFixture = async ({ genuine }: { readonly genuine: boolean }) => {
  const operator = generateEmulatorAccount({ lovelace: 30_000_000_000n });
  const contracts = await loadRealMidgardContractsForTest({
    txHash: "00".repeat(32),
    outputIndex: 0,
  });
  const authPolicy = contracts.referenceScriptAuth.policyId;
  const scripts: Record<ReserveRole, Script> = {
    "reserve spending": contracts.reserve.spendingScript,
    "reserve observer": contracts.reserve.withdrawalScript,
  };
  const hubUnit = toUnit(
    contracts.hubOracle.policyId,
    SDK.HUB_ORACLE_ASSET_NAME,
  );
  const hubOracleAddress = credentialToAddress(
    "Custom",
    scriptHashToCredential(contracts.hubOracle.policyId),
  );
  const foreignRoleUnit = (role: ReserveRole): string =>
    SDKStateQueue.referenceScriptAuthUnit(FOREIGN_POLICY, role);
  // Genesis outputs share one transaction id and take their account's
  // position as output index, so these sort before every genuine holder.
  const imposters = reserveRoles.flatMap((role) => [
    makeSeededScriptAccount({
      address: operator.address,
      assets: { lovelace: 4_000_000n },
      scriptRef: scripts[role],
    }),
    makeSeededScriptAccount({
      address: operator.address,
      assets: { lovelace: 5_000_000n, [foreignRoleUnit(role)]: 1n },
      scriptRef: scripts[role],
    }),
  ]);
  const holders = genuine
    ? reserveRoles.map((role) =>
        makeSeededScriptAccount({
          address: operator.address,
          assets: {
            lovelace: 3_000_000n,
            [SDKStateQueue.referenceScriptAuthUnit(authPolicy, role)]: 1n,
          },
          scriptRef: scripts[role],
        }),
      )
    : [];
  const emulator = new Emulator(
    [
      operator,
      ...imposters,
      ...holders,
      makeSeededScriptAccount({
        address: operator.address,
        assets: { lovelace: 11_000_000n },
      }),
      makeSeededScriptAccount({
        address: hubOracleAddress,
        assets: { lovelace: 3_000_000n, [hubUnit]: 1n },
        inlineDatum: Data.to(
          await Effect.runPromise(SDK.makeHubOracleDatum(contracts)),
          SDK.HubOracleDatum,
        ),
      }),
      makeSeededScriptAccount({
        address: contracts.reserve.spendingScriptAddress,
        assets: { lovelace: 3_000_000n },
      }),
      makeSeededScriptAccount({
        address: contracts.reserve.spendingScriptAddress,
        assets: { lovelace: 4_000_000n },
      }),
    ],
    EMULATOR_PROTOCOL_PARAMETERS,
  );
  registerZeroRewardScript(emulator, contracts.reserve.withdrawalScript);
  const lucid = await makeLucid(emulator, "Custom");
  lucid.selectWallet.fromSeed(operator.seedPhrase);

  const walletUtxos = await lucid.utxosAt(operator.address);
  const withScript = (role: ReserveRole) =>
    walletUtxos.filter(
      (utxo) =>
        utxo.scriptRef != null &&
        validatorToScriptHash(utxo.scriptRef) ===
          validatorToScriptHash(scripts[role]),
    );
  const holding = (role: ReserveRole) =>
    withScript(role).filter(
      (utxo) =>
        utxo.assets[SDKStateQueue.referenceScriptAuthUnit(authPolicy, role)],
    );
  const consolidate = () =>
    Effect.gen(function* () {
      const read = (address: string) =>
        Effect.promise(() => lucid.utxosAt(address));
      const reserveInputs = yield* read(
        contracts.reserve.spendingScriptAddress,
      );
      return yield* buildConsolidateReserveTxProgram(lucid, contracts, {
        hubOracleRefInput: findUtxoWithUnit(
          yield* read(hubOracleAddress),
          hubUnit,
        ),
        feeInput: findPureAdaUtxo(walletUtxos, 11_000_000n),
        reserveInputs,
        reserveOutputs: [{ lovelace: 7_000_000n }],
        referenceScriptsAddress: operator.address,
      });
    });
  return {
    consolidate,
    contracts,
    holding,
    lucid,
    operator,
    withScript,
  };
};

const referenceInputLabels = (tx: TxSignBuilder): readonly string[] => {
  const inputs = tx.toTransaction().body().reference_inputs();
  return Array.from({ length: inputs?.len() ?? 0 }, (_, index) => {
    const input = inputs!.get(index);
    return `${input.transaction_id().to_hex()}#${input.index().toString()}`;
  });
};

describe("reserve consolidation reference-script resolution", () => {
  it("references the role-token holder, not a lower-outRef copy of the script without its role token", async () => {
    const fixture = await makeFixture({ genuine: true });
    const { contracts, lucid } = fixture;

    const built = await Effect.runPromise(fixture.consolidate());
    const labels = referenceInputLabels(built.tx);
    await lucid.awaitTx(await submitWithWallet(built.tx));

    for (const role of reserveRoles) {
      const [holder, ...others] = fixture.holding(role);
      expect(holder).toBeDefined();
      expect(others).toHaveLength(0);
      const imposters = fixture
        .withScript(role)
        .filter((utxo) => outRefLabel(utxo) !== outRefLabel(holder!));
      expect(imposters).toHaveLength(2);
      for (const imposter of imposters) {
        expect(compareOutRefs(imposter, holder!)).toBeLessThan(0);
        expect(labels).not.toContain(outRefLabel(imposter));
      }
      expect(labels).toContain(outRefLabel(holder!));
    }
    const finalReserves = await lucid.utxosAt(
      contracts.reserve.spendingScriptAddress,
    );
    expect(finalReserves).toHaveLength(1);
    expect(finalReserves[0]!.assets).toEqual({ lovelace: 7_000_000n });
  });

  it("refuses to build when only copies of the script without its role token are published", async () => {
    const fixture = await makeFixture({ genuine: false });
    expect(fixture.withScript("reserve spending")).toHaveLength(2);
    expect(fixture.holding("reserve spending")).toHaveLength(0);

    const error = await Effect.runPromise(Effect.flip(fixture.consolidate()));
    const cause =
      error instanceof SDKStateQueue.StateQueueError
        ? error
        : (error as { readonly cause?: unknown }).cause;
    expect(cause).toBeInstanceOf(SDKStateQueue.StateQueueError);
    expect((cause as SDKStateQueue.StateQueueError).message).toBe(
      "Missing reference script",
    );
    expect(String((cause as SDKStateQueue.StateQueueError).cause)).toMatch(
      new RegExp(
        `^reserve (spending|observer) at ${fixture.operator.address} with role token Reserve(Spend|Observer)`,
        "u",
      ),
    );
  });
});
