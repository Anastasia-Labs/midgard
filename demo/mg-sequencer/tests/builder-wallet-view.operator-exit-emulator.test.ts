/**
 * Voluntary operator retirement and bond recovery funded from the node's
 * wallet view on the real compiled validators in the emulator. Companion
 * suites run forced retirement (`builder-wallet-view.operator-force-retire-emulator.test.ts`)
 * and duplicate-registration slashing (`builder-wallet-view.operator-slash-emulator.test.ts`)
 * in parallel.
 */
import "./helpers/follower-emulator-installed.js";

import { describe, expect, it } from "vitest";

import {
  recoverOperatorBondProgram,
  retireOperatorProgram,
} from "../src/transactions/operators/exit.retire-operator-program.js";
import { OperatorFundingShortfall } from "../src/transactions/operators/funding-preflight.js";
import {
  fundOwn,
  holdCoin,
  holdWholeWallet,
  largestCoin,
  refOf,
  viewOf,
} from "./helpers/builder-wallet-view.js";
import {
  appointedFixture,
  expectLanded,
  expectUntouched,
  OPERATOR_EXIT_VIEW_ECONOMICS,
  protocolOf,
  registerOperatorExitViewCleanup,
  runWithJournal,
} from "./helpers/builder-wallet-view.operator-exit-harness.js";
import { advanceEmulatorPastUnixTime } from "./helpers/operator-inactivity.js";

const { attach } = registerOperatorExitViewCleanup();

describe("operator exits funded from the node wallet view", () => {
  it("retires and recovers the bond from the view, never touching a coin a live intent holds, and both land", async () => {
    const { fixture, idle, scheduled } = await appointedFixture();
    const env = await attach({
      emulator: fixture.emulator,
      own: idle,
      payee: scheduled,
      protocol: protocolOf(fixture),
    });
    const lucid = await env.wallet();
    await fundOwn(env, 50_000_000n, await fixture.lucidFor(scheduled.keyHash));
    const held = largestCoin((await viewOf(env, lucid)).utxos);
    await holdCoin(env, lucid, held);
    // The provider still offers the held coin; the view does not.
    expect((await lucid.wallet().getUtxos()).map(refOf)).toContain(refOf(held));
    expect((await viewOf(env, lucid)).utxos.map(refOf)).not.toContain(
      refOf(held),
    );

    const retired = await runWithJournal(
      env,
      retireOperatorProgram(
        lucid,
        fixture.contracts,
        fixture.referenceScriptsAddress,
        {
          operatorKeyHash: idle.keyHash,
          mode: "voluntary",
          economics: OPERATOR_EXIT_VIEW_ECONOMICS,
        },
      ),
    );
    if (retired._tag === "Left") throw retired.left;
    expect(retired.right.retiredBondLovelace).toBe(900_000_000n);
    expectUntouched(env, refOf(held));
    await expectLanded(env, retired.right.txHash);

    advanceEmulatorPastUnixTime(
      fixture.emulator,
      retired.right.bondUnlockTime + 60_000n,
    );

    const recovered = await runWithJournal(
      env,
      recoverOperatorBondProgram(
        lucid,
        fixture.contracts,
        fixture.referenceScriptsAddress,
        { operatorKeyHash: idle.keyHash },
      ),
    );
    if (recovered._tag === "Left") throw recovered.left;
    expect(recovered.right.bondLovelace).toBe(900_000_000n);
    expectUntouched(env, refOf(held));
    await expectLanded(env, recovered.right.txHash);
  }, 600_000);

  it("refuses retirement at the funding preflight over the view when a live intent holds every own coin", async () => {
    const { fixture, idle, scheduled } = await appointedFixture();
    const env = await attach({
      emulator: fixture.emulator,
      own: idle,
      payee: scheduled,
      protocol: protocolOf(fixture),
    });
    const lucid = await env.wallet();
    const held = await holdWholeWallet(env, lucid, "inputs");
    const before = env.accepted.size;
    const refused = await runWithJournal(
      env,
      retireOperatorProgram(
        lucid,
        fixture.contracts,
        fixture.referenceScriptsAddress,
        {
          operatorKeyHash: idle.keyHash,
          mode: "voluntary",
          economics: OPERATOR_EXIT_VIEW_ECONOMICS,
        },
      ),
    );
    expect(refused._tag).toBe("Left");
    if (refused._tag === "Left") {
      expect(refused.left).toBeInstanceOf(OperatorFundingShortfall);
      expect(
        (refused.left as OperatorFundingShortfall).preflight.availableLovelace,
      ).toBe(0n);
    }
    expect(env.accepted.size).toBe(before);
    expect((await lucid.wallet().getUtxos()).map(refOf).sort()).toEqual(
      held.map(refOf).sort(),
    );
  }, 600_000);
});
