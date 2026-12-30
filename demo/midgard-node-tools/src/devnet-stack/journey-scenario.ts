import { daBackendOf } from "./da-backend.js";
import { USER_ROLES, type UserRole } from "./identities.js";
import type { Journey } from "./journey.js";
import { FatalJourneyError } from "./journey-cli.js";
import {
  recordOperatorL2FeeBaseline,
  runOperatorL2FeeCollection,
} from "./journey-fee-accounts.js";
import {
  drainResidue,
  expectedHoldings,
  jsonValue,
  type L2Utxo,
  sameValue,
  type Value,
} from "./journey-values.js";
import { servicePorts } from "./layout.js";

export type JourneyMode = "full" | "pre-pr";

const byLovelace = (utxos: readonly L2Utxo[]) =>
  [...utxos].sort((left, right) =>
    (right.value.lovelace ?? 0n) > (left.value.lovelace ?? 0n) ? 1 : -1,
  );

/** The scripted scenario. Every phase resumes from the journal. */
export const runScenario = async (
  journey: Journey,
  options: { idleMs: number; mode?: JourneyMode },
) => {
  const mode: JourneyMode = options.mode ?? "full";
  const recorded = journey.journal.get<JourneyMode>("mode");
  if (recorded === undefined) journey.journal.set("mode", mode);
  else if (recorded !== mode)
    throw new FatalJourneyError(
      `Cannot resume a ${recorded} journey in ${mode} mode`,
    );
  const v = journey.value.bind(journey);
  const lv = journey.l2Value.bind(journey);
  const holding = (label: string) => (utxos: readonly L2Utxo[]) =>
    byLovelace(
      utxos.filter((utxo) => (utxo.value[journey.l2Unit(label)] ?? 0n) > 0n),
    )[0]?.outRef;
  const adaOnly = (utxos: readonly L2Utxo[]) =>
    byLovelace(utxos.filter((utxo) => Object.keys(utxo.value).length === 1))[0]
      ?.outRef;
  const largest = (utxos: readonly L2Utxo[]) => byLovelace(utxos)[0]?.outRef;

  if (mode === "full") {
    await journey.phase("operator-l2-fees-baseline", async () => {
      await recordOperatorL2FeeBaseline(journey);
    });
  }
  if (mode === "pre-pr") {
    // Submit one multi-asset L1 deposit so pre-pr does not wait out the 180 s
    // L1 linked-list predecessor protection window on additional root inserts;
    // L2 transfers then distribute to userB and userC before concurrent tests.
    await journey.phase("deposits-pre-pr", async () => {
      await journey.deposit(
        "A1",
        "userA",
        v(2_000n, { tALPHA: 10_000n, tBETA: 5_000n, tGAMMA: 8_000n }),
      );
    });
  } else {
    await journey.phase("deposits-concurrent", async () => {
      await Promise.all([
        journey.deposit(
          "A1",
          "userA",
          v(2_000n, { tALPHA: 10_000n, tBETA: 5_000n }),
        ),
        journey.deposit("B1", "userB", v(1_500n, { tGAMMA: 8_000n })),
        journey.deposit("C1", "userC", v(1_000n)),
      ]);
    });
    await journey.phase("deposits-repeat", async () => {
      await Promise.all([
        journey.deposit("A2", "userA", v(500n, { tGAMMA: 3_000n })),
        journey.deposit("B2", "userB", v(400n, { tALPHA: 2_000n })),
      ]);
    });
  }
  await journey.phase("deposits-credited", async () => {
    for (const deposit of journey.deposits())
      await journey.waitCredited(deposit);
  });
  if (mode === "pre-pr") {
    await journey.phase("transfers-pre-pr-fanout", async () => {
      const toB = await journey.transfer(
        "T0a",
        "userA",
        "userB",
        lv(500n, { tGAMMA: 4_000n }),
      );
      await journey.waitTransfer(toB, "committed");
      const toC = await journey.transfer("T0b", "userA", "userC", lv(400n));
      await journey.waitTransfer(toC, "committed");
    });
  }
  await journey.phase("transfers-concurrent", async () => {
    const sent = await Promise.all([
      journey.transfer("T1", "userA", "userB", lv(100n, { tALPHA: 1_000n })),
      journey.transfer("T2", "userB", "userC", lv(50n, { tGAMMA: 500n })),
      journey.transfer("T3", "userC", "userA", lv(30n)),
    ]);
    for (const transfer of sent)
      await journey.waitTransfer(transfer, "committed");
  });
  await journey.phase("transfers-sequential", async () => {
    // Each spends what the one before produced, as soon as it is accepted.
    const chain: [string, UserRole, UserRole, Value][] = [
      ["T4", "userA", "userC", lv(20n, { tBETA: 300n })],
      ["T5", "userC", "userB", lv(10n, { tBETA: 100n })],
      ["T6", "userB", "userA", lv(5n, { tGAMMA: 50n })],
    ];
    for (const [id, from, to, amount] of chain) {
      const transfer = await journey.transfer(id, from, to, amount);
      await journey.waitTransfer(transfer, "accepted");
    }
    for (const transfer of journey.transfers())
      await journey.waitTransfer(transfer, "committed");
  });
  await journey.phase("idle", async () => {
    // A rerun idles only for what is left of the journaled period.
    let started = journey.journal.get<number>("idle:startedAt");
    if (started === undefined) {
      started = Date.now();
      journey.journal.set("idle:startedAt", started);
    }
    const remaining = Math.max(0, started + options.idleMs - Date.now());
    journey.log(
      `idle for ${Math.round(remaining / 1000)} s with no new activity`,
    );
    await journey.wait(remaining);
    await journey.waitReady();
  });
  if (mode === "pre-pr") {
    // Submit one multi-asset withdrawal so pre-pr verifies L2->L1 withdrawal
    // admission & mg-node projection without waiting 180 s per extra root insert.
    await journey.phase("withdrawals-pre-pr", async () => {
      await journey.withdraw("W1", "userA", 1, holding("tALPHA"));
    });
  } else {
    await journey.phase("withdrawals-concurrent", async () => {
      await Promise.all([
        journey.withdraw("W1", "userA", 1, holding("tALPHA")),
        journey.withdraw("W2", "userB", 1, holding("tGAMMA")),
        journey.withdraw("W3", "userC", 1, adaOnly),
      ]);
    });
  }
  if (mode === "pre-pr") {
    await journey.phase("pre-pr-verify", async () => {
      if (daBackendOf(journey.context).scheme === "committee-v1") {
        const retainedUrl = `http://127.0.0.1:${servicePorts(journey.context.run).publicRetainedDaHealth}`;
        await journey.until(
          "public retained-DA readiness",
          journey.deadlines.readyMs,
          async () => {
            const { status, body } = await journey.http("/readyz", retainedUrl);
            return status === 200 && body.ready !== false ? body : undefined;
          },
        );
      }
      for (const withdrawal of journey.withdrawals()) {
        await journey.until(
          `withdrawal ${withdrawal.withdrawalEventId} to be visible on mg-node`,
          journey.deadlines.readMs,
          async () => {
            const { status, body } = await journey.http(
              `/withdrawal-status?event_id=${withdrawal.withdrawalEventId}`,
              journey.readUrl,
            );
            if (status !== 200) return undefined;
            if (body.status === "refunded")
              throw new FatalJourneyError(
                `withdrawal ${withdrawal.withdrawalEventId} was refunded as invalid`,
              );
            if (body.validity != null && body.validity !== "WithdrawalIsValid")
              throw new FatalJourneyError(
                `withdrawal ${withdrawal.withdrawalEventId} is invalid (${JSON.stringify(body.validity)})`,
              );
            return body;
          },
        );
      }
      await journey.waitReady();
      journey.log(
        `pre-pr journey verified ${journey.deposits().length} deposits, ${journey.transfers().length} committed transfers, and ${journey.withdrawals().length} admitted withdrawals`,
      );
    });
    return;
  }
  await journey.phase("activity-after-withdrawals", async () => {
    await journey.withdraw("W4", "userA", 2, largest);
    await journey.deposit("B3", "userB", v(250n, { tBETA: 1_000n }));
    const transfer = await journey.transfer("T7", "userC", "userB", lv(5n));
    await journey.waitTransfer(transfer, "committed");
  });
  await journey.phase("final-drain", async () => {
    for (const deposit of journey.deposits())
      await journey.waitCredited(deposit);
    for (const withdrawal of journey.withdrawals())
      await journey.waitPaidOut(withdrawal);
    await journey.until(
      "the node to drain all pending work",
      journey.deadlines.drainMs,
      async () => {
        const status = await journey.pipeline();
        // Thrown as "not yet", so the wait's reports and deadline name it.
        const residue = drainResidue(status);
        if (residue.length > 0)
          throw new Error(`not drained: ${residue.join("; ")}`);
        return status;
      },
    );
  });
  await journey.phase("operator-l2-fees", async () => {
    await runOperatorL2FeeCollection(journey);
  });
  await journey.phase("holdings", async () => {
    const { holdings, feeBound } = expectedHoldings(
      journey.deposits(),
      journey.transfers(),
      journey.withdrawals(),
    );
    const problems: string[] = [];
    for (const user of USER_ROLES) {
      const actual = await journey.l2Totals(user);
      const { lovelace: actualAda = 0n, ...actualTokens } = actual;
      const { lovelace: expectedAda = 0n, ...expectedTokens } = holdings[user];
      if (!sameValue(actualTokens, expectedTokens))
        problems.push(
          `${user} tokens ${JSON.stringify(jsonValue(actualTokens))} != ${JSON.stringify(jsonValue(expectedTokens))}`,
        );
      if (actualAda > expectedAda || actualAda < expectedAda - feeBound[user])
        problems.push(
          `${user} lovelace ${actualAda} outside [${expectedAda - feeBound[user]}, ${expectedAda}]`,
        );
      journey.log(`${user} L2 holdings ${JSON.stringify(jsonValue(actual))}`);
    }
    if (problems.length > 0) throw new FatalJourneyError(problems.join("; "));
  });
};
