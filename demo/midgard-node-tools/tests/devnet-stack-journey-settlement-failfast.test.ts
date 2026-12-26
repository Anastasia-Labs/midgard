/**
 * A payout wait gives up early, long before its deadline, only when
 * settlement health stays in error naming this withdrawal, when the
 * withdrawal is refunded as invalid, or when the settlement worker keeps
 * crashing; another event's errors never end it.
 */
import { afterEach, describe, expect, it } from "vitest";

import {
  FatalJourneyError,
  JourneyDeadlineError,
  type WithdrawalRecord,
} from "../src/devnet-stack/journey.js";
import {
  fakeContext,
  json,
  makeJourney,
  removeFakeContexts,
} from "./devnet-stack-journey.fixtures.js";

afterEach(removeFakeContexts);

const withdrawal: WithdrawalRecord = {
  user: "userC",
  l2OutRef: "cc#0",
  l1Address: "addr_test1",
  txHash: "tx-cc#0",
  withdrawalEventId: "event-cc#0",
  l2Value: { lovelace: "5000000" },
};

type Health = {
  readonly state: string;
  readonly detail: string;
  readonly workerFailures?: object;
};

/** The node: /withdrawal-status answers `statuses` in turn, /readyz answers
 * `health` in turn (503 once error), Kupo returns the payout; the last answer
 * of each repeats. */
const node = (
  health: readonly Health[],
  statuses: readonly string[] = ["projected"],
) => {
  const healthAnswers = [...health];
  const statusAnswers = [...statuses];
  const next = <T>(answers: T[]): T =>
    answers.length > 1 ? answers.shift()! : answers[0]!;
  return (async (input: string | URL) => {
    const url = String(input);
    if (url.includes("/withdrawal-status")) {
      return json(200, { status: next(statusAnswers) });
    }
    if (url.includes("/readyz")) {
      const settlement = next(healthAnswers);
      return json(settlement.state === "error" ? 503 : 200, {
        ready: false,
        settlement,
      });
    }
    return json(200, [{ value: { coins: 5_000_000 } }]);
  }) as unknown as typeof globalThis.fetch;
};
const sleep = (ms: number) =>
  new Promise<void>((resolve) => setTimeout(resolve, Math.max(ms, 5)));
const projectedThenSettled = () => [
  ...Array.from({ length: 30 }, () => "projected"),
  "settled",
];

const awaitedFailure = {
  state: "error",
  detail: `settlement withdrawal event-cc#0 direct settle: transactionStatus ab: socket hang up\n    at stack`,
};
const otherFailure = {
  state: "error",
  detail: "settlement deposit event-other absorb: insufficient fee input",
};
const waiting = {
  state: "waiting",
  detail: "settlement idle",
};
const crashDetail =
  "Worker terminated due to reaching memory limit: JS heap out of memory (last reported error: none)";
const crashLoop = {
  state: "error",
  detail: `${crashDetail}\n    at stack`,
  workerFailures: { count: 3, since: 0, last: crashDetail },
};

describe("a payout wait's settlement fail-fast", () => {
  it("fails at once when the withdrawal is refunded as invalid", async () => {
    const { journey } = makeJourney(fakeContext(), {
      fetch: node([waiting], ["refunded"]),
      sleep,
    });
    await expect(journey.waitPaidOut(withdrawal)).rejects.toThrow(
      FatalJourneyError,
    );
    await expect(journey.waitPaidOut(withdrawal)).rejects.toThrow(
      /refunded as invalid/u,
    );
  });

  it("gives up once settlement health stays 'error' naming it", async () => {
    const { journey } = makeJourney(fakeContext(), {
      fetch: node([awaitedFailure]),
      sleep,
      deadlines: { payoutMs: 60 * 60_000, settlementErrorMs: 50 },
    });
    const started = Date.now();
    const failure = journey.waitPaidOut(withdrawal);
    await expect(failure).rejects.toThrow(FatalJourneyError);
    await expect(failure).rejects.toThrow(
      /settlement health has been 'error' for event-cc#0 for \d+ s \(bound 0\.05 s\): settlement withdrawal event-cc#0 direct settle: transactionStatus ab: socket hang up$/u,
    );
    expect(Date.now() - started).toBeLessThan(10_000);
  });

  it("gives up once the settlement worker keeps crashing, whatever its detail names", async () => {
    const { journey } = makeJourney(fakeContext(), {
      fetch: node([crashLoop]),
      sleep,
      deadlines: { payoutMs: 60 * 60_000, settlementErrorMs: 50 },
    });
    await expect(journey.waitPaidOut(withdrawal)).rejects.toThrow(
      /the settlement worker has kept failing \(3 runs in a row\) for \d+ s \(bound 0\.05 s\): Worker terminated due to reaching memory limit/u,
    );
  });

  it("gives up once the settlement worker keeps dying waiting to start", async () => {
    const workerFailures = {
      count: 4,
      since: 0,
      last: "Settlement wallet identity missing (worker exited 1)",
    };
    const loop = [
      {
        state: "starting",
        detail: "settlement worker starting",
        workerFailures,
      },
      { state: "error", detail: workerFailures.last, workerFailures },
    ];
    const { journey } = makeJourney(fakeContext(), {
      fetch: node(Array.from({ length: 41 }, (_, i) => loop[i % 2]!)),
      sleep,
      deadlines: { payoutMs: 5_000, settlementErrorMs: 50 },
    });
    await expect(journey.waitPaidOut(withdrawal)).rejects.toThrow(
      /settlement worker has kept failing \(4 runs in a row\)/u,
    );
  });

  it("keeps waiting while another event's error repeats, and names it on timeout", async () => {
    const { journey, logs } = makeJourney(fakeContext(), {
      fetch: node([otherFailure], projectedThenSettled()),
      sleep,
      deadlines: { payoutMs: 60 * 60_000, settlementErrorMs: 50 },
    });
    await journey.waitPaidOut(withdrawal);
    expect(logs.at(-1)).toBe("withdrawal event-cc#0 paid out exactly");

    const timedOut = makeJourney(fakeContext(), {
      fetch: node([otherFailure]),
      deadlines: { payoutMs: 0 },
    }).journey;
    const failure = timedOut.waitPaidOut(withdrawal);
    await expect(failure).rejects.toThrow(JourneyDeadlineError);
    await expect(failure).rejects.toThrow(
      `withdrawal in status projected; settlement error: ${otherFailure.detail}`,
    );
  });

  it("keeps waiting through healthy waits and interrupted errors, naming the health it saw", async () => {
    const { journey, logs } = makeJourney(fakeContext(), {
      fetch: node(
        [
          ...Array.from({ length: 30 }, (_, i) =>
            i % 3 === 0 ? awaitedFailure : waiting,
          ),
          waiting,
        ],
        projectedThenSettled(),
      ),
      sleep,
      deadlines: { payoutMs: 60 * 60_000, settlementErrorMs: 50 },
    });
    await journey.waitPaidOut(withdrawal);
    expect(logs.at(-1)).toBe("withdrawal event-cc#0 paid out exactly");

    const timedOut = makeJourney(fakeContext(), {
      fetch: node([waiting]),
      deadlines: { payoutMs: 0 },
    }).journey;
    await expect(timedOut.waitPaidOut(withdrawal)).rejects.toThrow(
      `withdrawal in status projected; settlement waiting: ${waiting.detail}`,
    );
  });
});
