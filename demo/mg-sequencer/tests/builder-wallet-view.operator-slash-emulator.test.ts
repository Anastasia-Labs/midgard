/**
 * Duplicate operator registration slashing funded from the node's wallet view
 * on the real compiled validators in the emulator. Companion to
 * `builder-wallet-view.operator-exit-emulator.test.ts` and
 * `builder-wallet-view.operator-force-retire-emulator.test.ts`.
 */
import "./helpers/follower-emulator-installed.js";

import {
  generateEmulatorAccount,
  paymentCredentialOf,
} from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { slashDuplicateOperatorProgram } from "../src/transactions/operators/exit.slash-duplicate-operator-program.js";
import {
  collateralsOf,
  fundOwn,
  holdCoin,
  refOf,
} from "./helpers/builder-wallet-view.js";
import {
  expectLanded,
  expectUntouched,
  lastAccepted,
  OPERATOR_EXIT_VIEW_ECONOMICS,
  registerOperatorExitViewCleanup,
  runWithJournal,
} from "./helpers/builder-wallet-view.operator-exit-harness.js";
import { initOperatorExitFixture } from "./operator-exit-emulator.build-operator-exit-snapshot.js";
import { forceRegisterOperator } from "./operator-exit-emulator.force-activate-operator.js";

const { attach } = registerOperatorExitViewCleanup();

describe("duplicate operator slashing funded from the node wallet view", () => {
  it("slashes a duplicate registration with collateral from the view, never the larger coin a live intent holds, and it lands", async () => {
    const fixture = await initOperatorExitFixture();
    const { lucid: operator, contracts, operatorKeyHash, emulator } = fixture;
    await forceRegisterOperator({
      fixture,
      operatorLucid: operator,
      operatorKeyHash,
    });
    emulator.awaitSlot(3);
    await forceRegisterOperator({
      fixture,
      operatorLucid: operator,
      operatorKeyHash,
    });

    const slasher = generateEmulatorAccount({ lovelace: 0n });
    const env = await attach({
      emulator,
      own: slasher,
      payee: generateEmulatorAccount({ lovelace: 0n }),
      protocol: {
        contracts,
        referenceScriptAddresses: [
          await fixture.referenceScriptsLucid.wallet().address(),
        ],
      },
    });
    const lucid = await env.wallet();
    // The fixture pinned the operator's wallet; fund from the provider.
    operator.clearUTxOOverride();
    const held = await fundOwn(env, 2_000_000_000n, operator);
    const spare = await fundOwn(env, 1_000_000_000n, operator);
    await holdCoin(env, lucid, held);

    const slashed = await runWithJournal(
      env,
      slashDuplicateOperatorProgram(
        lucid,
        contracts,
        await fixture.referenceScriptsLucid.wallet().address(),
        { operatorKeyHash, economics: OPERATOR_EXIT_VIEW_ECONOMICS },
      ),
    );
    if (slashed._tag === "Left") throw slashed.left;
    expect(slashed.right.feeLovelace).toBe(500_000_000n);
    expect(slashed.right.bountyLovelace).toBe(400_000_000n);
    expect(slashed.right.bountyClaimantKeyHash).toBe(
      paymentCredentialOf(slasher.address)?.hash,
    );
    expectUntouched(env, refOf(held));
    expect(collateralsOf(lastAccepted(env))).toContain(refOf(spare));
    await expectLanded(env, slashed.right.txHash);
  }, 600_000);
});
