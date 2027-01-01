import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKOperators from "@al-ft/midgard-sdk/operators";
import {
  generateEmulatorAccount,
  Lucid,
  type LucidEvolution,
} from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { registerOperatorProgram } from "../src/transactions/register-active-operator.activate-registered-operator-program.js";
import { withoutFollowerJournal } from "./helpers/intent-journal.js";
import {
  advanceEmulatorPastUnixTime,
  appointFirstSchedulerOperator,
  initOperatorInactivityFixture,
  strikeOperatorToMaxStrikes,
} from "./helpers/operator-inactivity.js";
import {
  BOND_LOVELACE,
  INACTIVITY_SLASHING_PENALTY_LOVELACE,
  initOperatorExitFixture,
  type OperatorExitFixture,
  resolveOperatorExitScriptRefs,
  runProgram,
} from "./operator-exit-emulator.build-operator-exit-snapshot.js";
import {
  alignMs,
  buildRetireTx,
  fetchDirectorySnapshot,
  fundAccount,
  keyHashOf,
  recoverOperatorBond,
  registerAndActivate,
  type RetireFixture,
  retireOperator,
  submitSigned,
  walletLovelace,
} from "./operator-exit-emulator.build-retire-tx.js";
import { expectOnChainRefusal } from "./operator-exit-emulator.force-activate-operator.js";

describe("operator exit emulator", () => {
  it("retires an unscheduled operator and returns the bond on recovery", async () => {
    const fixture = await initOperatorExitFixture();
    const { lucid, contracts, operatorKeyHash, emulator } = fixture;
    await registerAndActivate({
      operatorLucid: lucid,
      referenceScriptsLucid: fixture.referenceScriptsLucid,
      contracts,
      emulator,
    });

    const beforeRetire = await fetchDirectorySnapshot(lucid, contracts);
    expect(beforeRetire.scheduler.datum).toEqual("NoActiveOperators");
    expect(
      SDKOperators.findNodeByKey(beforeRetire.active, operatorKeyHash),
    ).toBeDefined();

    const { layout, tx: retireTx } = await buildRetireTx({
      fixture,
      submitterLucid: lucid,
      operatorKeyHash,
      mode: "voluntary",
    });
    // The scheduler names nobody, so the retirement only has to reference it.
    expect(layout.schedulerSync.kind).toEqual("OperatorIsInactive");
    const expectedUnlockTime = SDKOperators.retirementBondUnlockTimeOfValidTo(
      BigInt(
        lucid.slotToUnixTime(Number(retireTx.toTransaction().body().ttl()!)),
      ),
    );
    await submitSigned(lucid, retireTx);

    const afterRetire = await fetchDirectorySnapshot(lucid, contracts);
    expect(
      SDKOperators.findNodeByKey(afterRetire.active, operatorKeyHash),
    ).toBeUndefined();
    const retiredNode = SDKOperators.findNodeByKey(
      afterRetire.retired,
      operatorKeyHash,
    );
    if (retiredNode === undefined) {
      throw new Error("Expected a retired-operators node for the operator");
    }
    expect(retiredNode.utxo.assets["lovelace"]).toEqual(BOND_LOVELACE);
    // Retirement computes `bond_unlock_time = retire_valid_to + M + max_validity_range_length`.
    expect(retiredNode.retired?.bond_unlock_time).toEqual(expectedUnlockTime);
    expect(afterRetire.scheduler.datum).toEqual("NoActiveOperators");

    const status = SDKOperators.deriveOperatorStatus(
      afterRetire,
      operatorKeyHash,
      BigInt(emulator.now()),
      { maxInactivityStrikes: 5n },
    );
    expect(status.state).toEqual("retired");
    expect(status.duplicate).toBe(false);
    expect(status.bondLovelace).toEqual(BOND_LOVELACE);
    expect(status.bondUnlockTime).toEqual(expectedUnlockTime);
    expect(status.bondRecoveryAllowedNow).toBe(false);
    expect(status.bondRecoveryAllowedFrom).toEqual(expectedUnlockTime + 1n);
    expect(status.holdsShift).toBe(false);

    // Recovering before `bond_unlock_time` is refused on chain.
    await expectOnChainRefusal(() =>
      recoverOperatorBond({
        fixture,
        submitterLucid: lucid,
        operatorKeyHash,
      }),
    );

    // A retired key must not be able to register again, and the node has to
    // say so locally instead of building a transaction that gets slashed.
    await expect(
      runProgram(
        withoutFollowerJournal(
          registerOperatorProgram(
            lucid,
            contracts,
            BOND_LOVELACE,
            fixture.referenceScriptsLucid,
          ),
        ),
      ),
    ).rejects.toThrow(/already in the operator directory/);

    // Advance chain time past `bond_unlock_time` plus `exitValidityWindow`'s
    // 60s lookback so the recovery lower bound is strictly after unlock.
    advanceEmulatorPastUnixTime(emulator, expectedUnlockTime + 65_000n);
    const unlockedStatus = SDKOperators.deriveOperatorStatus(
      afterRetire,
      operatorKeyHash,
      BigInt(emulator.now()),
      { maxInactivityStrikes: 5n },
    );
    expect(unlockedStatus.bondRecoveryAllowedNow).toBe(true);

    const balanceBeforeRecovery = await walletLovelace(lucid);
    await recoverOperatorBond({
      fixture,
      submitterLucid: lucid,
      operatorKeyHash,
    });
    const balanceAfterRecovery = await walletLovelace(lucid);
    const delta = balanceAfterRecovery - balanceBeforeRecovery;
    expect(delta).toBeLessThanOrEqual(BOND_LOVELACE);
    expect(delta).toBeGreaterThan(BOND_LOVELACE - 5_000_000n);
    expect(
      (await fetchDirectorySnapshot(lucid, contracts)).retired,
    ).toHaveLength(1);
  }, 240_000);

  it("refuses a retirement the operator did not sign, and a forced retirement below the strike limit", async () => {
    const fixture = await initOperatorExitFixture();
    const { lucid, contracts, operatorKeyHash, emulator } = fixture;
    await registerAndActivate({
      operatorLucid: lucid,
      referenceScriptsLucid: fixture.referenceScriptsLucid,
      contracts,
      emulator,
    });

    const unsignedRefusal = await expectOnChainRefusal(() =>
      buildRetireTx({
        fixture,
        submitterLucid: lucid,
        operatorKeyHash,
        mode: "voluntary",
        overrides: { requireOperatorSignature: false },
      }),
    );
    expect(unsignedRefusal).toContain("operator retirement tx");

    // Strikes are 0 on a freshly activated node, so the penalized route must
    // be refused on chain even though its fee is exactly the penalty. A forced
    // retirement is permissionless, so a stranger submits it from one coin,
    // which backs the collateral and funds the min-ADA top-ups.
    const forcedSubmitter = generateEmulatorAccount({ lovelace: 0n });
    await fundAccount(lucid, forcedSubmitter.address, 500_000_000n);
    const forcedSubmitterLucid = await Lucid(emulator, "Custom");
    forcedSubmitterLucid.selectWallet.fromSeed(forcedSubmitter.seedPhrase);
    const forcedRefusal = await expectOnChainRefusal(() =>
      buildRetireTx({
        fixture,
        submitterLucid: forcedSubmitterLucid,
        operatorKeyHash,
        mode: "forced-inactivity",
      }),
    );
    expect(forcedRefusal).toContain("operator retirement tx");

    // The operator is still active: neither refusal changed the directory.
    const snapshot = await fetchDirectorySnapshot(lucid, contracts);
    expect(
      SDKOperators.findNodeByKey(snapshot.active, operatorKeyHash),
    ).toBeDefined();
    expect(snapshot.retired).toHaveLength(1);
  }, 240_000);

  // The forced (partially slashed) retirement only succeeds once an active
  // node carries `inactivity_strikes >= 5`, which is reachable only through
  // the active-operators `StrikeForInactivity` spend path — so this case runs
  // on the inactivity fixture, whose helpers drive that path.
  it("retires a struck operator without its signature, paying exactly the inactivity penalty", async () => {
    const inactivity = await initOperatorInactivityFixture(1);
    const scriptRefs = await resolveOperatorExitScriptRefs(
      inactivity.referenceScriptsLucid,
      inactivity.contracts,
    );
    const fixture: RetireFixture = {
      emulator: inactivity.emulator,
      contracts: inactivity.contracts,
      scriptRefs,
    };
    const { contracts } = inactivity;
    await appointFirstSchedulerOperator(inactivity);
    const operatorKeyHash = inactivity.operators[0]?.keyHash;
    if (operatorKeyHash === undefined) {
      throw new Error("The inactivity fixture carries no operator");
    }
    const { inactivityStrikes } = await strikeOperatorToMaxStrikes(
      inactivity,
      operatorKeyHash,
    );
    expect(inactivityStrikes).toBeGreaterThanOrEqual(
      SDK.MAX_INACTIVITY_STRIKES,
    );

    // At the cap the operator may no longer leave on its own terms.
    const cappedRefusal = await expectOnChainRefusal(() =>
      retireOperator({
        fixture,
        submitterLucid: inactivity.lucid,
        operatorKeyHash,
        mode: "voluntary",
      }),
    );
    expect(cappedRefusal).toContain("operator retirement tx");

    // One coin: it backs the collateral and covers the retired list's min-ADA
    // top-ups, since collateral is only taken when phase-2 validation fails.
    const stranger = generateEmulatorAccount({ lovelace: 0n });
    await fundAccount(inactivity.lucid, stranger.address, 500_000_000n);
    const strangerLucid = await Lucid(inactivity.emulator, "Custom");
    strangerLucid.selectWallet.fromSeed(stranger.seedPhrase);

    const beforeRetire = await fetchDirectorySnapshot(strangerLucid, contracts);
    const activeNode = SDKOperators.findNodeByKey(
      beforeRetire.active,
      operatorKeyHash,
    );
    if (activeNode?.active === undefined || activeNode.active === null) {
      throw new Error("Expected the struck operator to still be active");
    }

    // Nobody signs for the operator: a forced retirement is permissionless.
    const validFrom = alignMs(strangerLucid, BigInt(inactivity.emulator.now()));
    const validTo = validFrom + 120_000n;
    const { tx } = await buildRetireTx({
      fixture,
      submitterLucid: strangerLucid,
      operatorKeyHash,
      mode: "forced-inactivity",
      validity: { validFrom, validTo },
    });
    expect(tx.toTransaction().body().fee()).toEqual(
      INACTIVITY_SLASHING_PENALTY_LOVELACE,
    );
    await submitSigned(strangerLucid, tx);

    const afterRetire = await fetchDirectorySnapshot(strangerLucid, contracts);
    expect(
      SDKOperators.findNodeByKey(afterRetire.active, operatorKeyHash),
    ).toBeUndefined();
    const retiredNode = SDKOperators.findNodeByKey(
      afterRetire.retired,
      operatorKeyHash,
    );
    if (retiredNode?.retired === undefined || retiredNode.retired === null) {
      throw new Error("Expected the struck operator to be retired");
    }
    // The penalty is kept back from the bond: 900 ADA in, 800 ADA parked.
    expect(retiredNode.utxo.assets["lovelace"]).toEqual(
      BOND_LOVELACE - INACTIVITY_SLASHING_PENALTY_LOVELACE,
    );
    expect(retiredNode.retired.bond_unlock_time).toEqual(
      SDKOperators.retirementBondUnlockTimeOfValidTo(validTo),
    );
  }, 600_000);

  it("refuses bond recovery that the retired operator did not sign", async () => {
    const fixture = await initOperatorExitFixture();
    const { lucid, contracts, operatorKeyHash, emulator } = fixture;
    await registerAndActivate({
      operatorLucid: lucid,
      referenceScriptsLucid: fixture.referenceScriptsLucid,
      contracts,
      emulator,
    });
    await retireOperator({
      fixture,
      submitterLucid: lucid,
      operatorKeyHash,
      mode: "voluntary",
    });
    const retiredSnapshot = await fetchDirectorySnapshot(lucid, contracts);
    const retiredUnlock = SDKOperators.findNodeByKey(
      retiredSnapshot.retired,
      operatorKeyHash,
    )?.retired?.bond_unlock_time;
    if (retiredUnlock === undefined) {
      throw new Error("Expected retired node after retirement");
    }
    advanceEmulatorPastUnixTime(emulator, retiredUnlock + 65_000n);

    const stranger = generateEmulatorAccount({ lovelace: 0n });
    await fundAccount(lucid, stranger.address, 2_000_000_000n);
    const strangerLucid = await Lucid(emulator, "Custom");
    strangerLucid.selectWallet.fromSeed(stranger.seedPhrase);

    const refusal = await expectOnChainRefusal(() =>
      recoverOperatorBond({
        fixture,
        submitterLucid: strangerLucid,
        operatorKeyHash,
        overrides: { requireOperatorSignature: false },
      }),
    );
    expect(refusal).toContain("operator bond recovery tx");

    const snapshot = await fetchDirectorySnapshot(lucid, contracts);
    expect(
      SDKOperators.findNodeByKey(snapshot.retired, operatorKeyHash),
    ).toBeDefined();
  }, 240_000);
});

/** A funded wallet that is neither an operator nor the reference-script payer. */
export const newFundedWallet = async (
  fixture: OperatorExitFixture,
  lovelace: bigint,
): Promise<LucidEvolution> => {
  const account = generateEmulatorAccount({ lovelace: 0n });
  await fundAccount(fixture.lucid, account.address, lovelace);
  const wallet = await Lucid(fixture.emulator, "Custom");
  wallet.selectWallet.fromSeed(account.seedPhrase);
  return wallet;
};

/** A second, fully activated operator on the same fixture. */
export const addActivatedOperator = async (
  fixture: OperatorExitFixture,
): Promise<{
  readonly lucid: LucidEvolution;
  readonly operatorKeyHash: string;
}> => {
  const operatorLucid = await newFundedWallet(fixture, 3_000_000_000n);
  await registerAndActivate({
    operatorLucid,
    referenceScriptsLucid: fixture.referenceScriptsLucid,
    contracts: fixture.contracts,
    emulator: fixture.emulator,
  });
  return {
    lucid: operatorLucid,
    operatorKeyHash: await keyHashOf(operatorLucid),
  };
};
