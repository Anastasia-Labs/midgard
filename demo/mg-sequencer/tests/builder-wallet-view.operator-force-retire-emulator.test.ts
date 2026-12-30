/**
 * Forced operator retirement funded from the node's wallet view on the real
 * compiled validators in the emulator. Companion to
 * `builder-wallet-view.operator-exit-emulator.test.ts` and
 * `builder-wallet-view.operator-slash-emulator.test.ts`.
 */
import "./helpers/follower-emulator-installed.js";

import { describe, expect, it } from "vitest";

import { retireOperatorProgram } from "../src/transactions/operators/exit.retire-operator-program.js";
import {
  collateralsOf,
  fundOwn,
  holdCoin,
  largestCoin,
  refOf,
  viewOf,
} from "./helpers/builder-wallet-view.js";
import {
  expectLanded,
  expectUntouched,
  lastAccepted,
  OPERATOR_EXIT_VIEW_ECONOMICS,
  protocolOf,
  registerOperatorExitViewCleanup,
  runWithJournal,
} from "./helpers/builder-wallet-view.operator-exit-harness.js";
import { initMaxStruckTwoOperatorFixture } from "./helpers/operator-inactivity.js";

const { attach } = registerOperatorExitViewCleanup();

describe("operator forced retirement funded from the node wallet view", () => {
  it("force-retires with collateral and funding from the view, never the larger coin a live intent holds, and it lands", async () => {
    // The idle holder struck the scheduled operator up to the limit; now it
    // force-retires it from its own node.
    const {
      fixture,
      holder: idle,
      struck: scheduled,
    } = await initMaxStruckTwoOperatorFixture();
    const env = await attach({
      emulator: fixture.emulator,
      own: idle,
      payee: scheduled,
      protocol: protocolOf(fixture),
    });
    const lucid = await env.wallet();
    const spare = await fundOwn(
      env,
      400_000_000n,
      await fixture.lucidFor(scheduled.keyHash),
    );
    const held = largestCoin((await viewOf(env, lucid)).utxos);
    expect(refOf(held)).not.toBe(refOf(spare));
    await holdCoin(env, lucid, held);

    const forced = await runWithJournal(
      env,
      retireOperatorProgram(
        lucid,
        fixture.contracts,
        fixture.referenceScriptsAddress,
        {
          operatorKeyHash: scheduled.keyHash,
          mode: "forced-inactivity",
          economics: OPERATOR_EXIT_VIEW_ECONOMICS,
        },
      ),
    );
    if (forced._tag === "Left") throw forced.left;
    expect(forced.right.retiredBondLovelace).toBe(800_000_000n);
    expectUntouched(env, refOf(held));
    expect(collateralsOf(lastAccepted(env))).toContain(refOf(spare));
    await expectLanded(env, forced.right.txHash);
  }, 600_000);
});
