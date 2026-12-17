import { afterEach, describe, expect, it } from "vitest";

import {
  recordOperatorL2FeeBaseline,
  runOperatorL2FeeCollection,
} from "../src/devnet-stack/journey.js";
import {
  exited,
  fakeContext,
  json,
  makeJourney,
  removeFakeContexts,
  scriptedCli,
} from "./devnet-stack-journey.fixtures.js";

afterEach(removeFakeContexts);

const RESERVE_ADDRESS = "addr_test1wq_synthetic_reserve";

const idle = {
  pendingPool: { txs: "0" },
  localResidue: { mempoolTxCount: "0", processedMempoolTxCount: "0" },
  stateQueue: { queueLength: 0, unconfirmedSubmittedBlockTxHash: null },
  pendingBlockFinalizations: { oldestActive: null },
  settlement: {
    state: "waiting",
    inFlightTxs: "0",
    readyWithdrawals: "0",
    readyDeposits: "0",
  },
};

const inspectAccount = (keyHash: string, accrued: bigint) => () =>
  exited(0, {
    feeAccounts: {
      rootPresent: true,
      accounts:
        accrued === 0n && keyHash === ""
          ? []
          : [
              {
                keyHash,
                accruedLovelace: accrued.toString(),
                minAdaLovelace: "1500000",
              },
            ],
    },
  });

const utxos = (lovelace: bigint) => () =>
  exited(0, {
    utxos: [
      {
        txHash: "aa".repeat(32),
        outputIndex: 0,
        assets: { lovelace: lovelace.toString() },
      },
    ],
  });

/** One deposit each and one transfer, whose sender paid a 3,100 lovelace fee. */
const seedActivity = (
  journey: ReturnType<typeof makeJourney>["journey"],
): void => {
  for (const [id, user, lovelace] of [
    ["A1", "userA", "2000000000"],
    ["B1", "userB", "1500000000"],
    ["C1", "userC", "1000000000"],
  ] as const)
    journey.journal.set(`deposit:${id}`, {
      user,
      value: { lovelace },
      txHash: `d-${id}`,
      eventId: `e-${id}`,
    });
  journey.journal.set("transfer:T1", {
    from: "userA",
    to: "userB",
    value: { lovelace: "100000000" },
    txId: "t1",
    selectedInputs: ["e-A1#0"],
  });
};

const balancesAfterTransfer = [
  utxos(1_900_000_000n - 3_100n),
  utxos(1_600_000_000n),
  utxos(1_000_000_000n),
];

const kupoReserve = (lovelace: bigint) =>
  json(200, [{ value: { coins: lovelace.toString(), assets: {} } }]);

describe("devnet-stack operator L2 fee baseline", () => {
  it("waits for the node to drain, then records what the fee accounts already hold", async () => {
    const context = fakeContext();
    const cli = scriptedCli(inspectAccount("ab".repeat(28), 4_170n));
    const statuses = [
      json(200, {
        ...idle,
        stateQueue: { ...idle.stateQueue, queueLength: 1 },
      }),
      json(200, idle),
    ];
    const { journey } = makeJourney(context, {
      runCli: cli.runCli,
      fetch: (async () => statuses.shift()!) as unknown as typeof fetch,
    });
    await recordOperatorL2FeeBaseline(journey);
    expect(statuses).toEqual([]);
    expect(cli.calls.map((call) => call.args[0])).toEqual(["inspect"]);
    expect(journey.journal.get("fee-accounts:baseline")).toBe("4170");
    // A rerun reads nothing again.
    await recordOperatorL2FeeBaseline(journey);
    expect(cli.calls).toHaveLength(1);
  });

  it("keeps a zero baseline for a journey that already journaled a transfer", async () => {
    const cli = scriptedCli();
    const { journey } = makeJourney(fakeContext(), { runCli: cli.runCli });
    seedActivity(journey);
    await recordOperatorL2FeeBaseline(journey);
    expect(cli.calls).toEqual([]);
    expect(journey.journal.get("fee-accounts:baseline")).toBe("0");
  });

  it("takes the users' fees for exactly what the fee accounts gained since the baseline, and claims all of it", async () => {
    const context = fakeContext();
    const { journey: helper } = makeJourney(context);
    const operator = helper.operatorPaymentKeyHash();
    const reserve = 10_000_000_000n;
    const cli = scriptedCli(
      ...balancesAfterTransfer,
      // 4,170 lovelace from before the journey and its own 3,100.
      inspectAccount(operator, 7_270n),
      () =>
        exited(0, {
          status: "claimed",
          operatorKeyHash: operator,
          claimedLovelace: "7270",
          txHash: "claimtx",
        }),
      inspectAccount(operator, 0n),
      () =>
        exited(0, {
          status: "closed",
          operatorKeyHash: operator,
          txHash: "closetx",
        }),
      inspectAccount("", 0n),
    );
    const reserves = [kupoReserve(reserve), kupoReserve(reserve - 7_270n)];
    const { journey } = makeJourney(context, {
      runCli: cli.runCli,
      fetch: (async () => reserves.shift()!) as unknown as typeof fetch,
      reserveAddress: RESERVE_ADDRESS,
    });
    seedActivity(journey);
    journey.journal.set("fee-accounts:baseline", "4170");
    await runOperatorL2FeeCollection(journey);
    expect(journey.journal.get(`fee-accounts:claimed:${operator}`)).toEqual({
      txHash: "claimtx",
      claimedLovelace: "7270",
    });
  });

  it("refuses to claim when the fee accounts gained more than the users paid since the baseline", async () => {
    const context = fakeContext();
    const { journey: helper } = makeJourney(context);
    const { journey } = makeJourney(context, {
      runCli: scriptedCli(
        ...balancesAfterTransfer,
        inspectAccount(helper.operatorPaymentKeyHash(), 7_271n),
      ).runCli,
      reserveAddress: RESERVE_ADDRESS,
    });
    seedActivity(journey);
    journey.journal.set("fee-accounts:baseline", "4170");
    await expect(runOperatorL2FeeCollection(journey)).rejects.toThrow(
      "accrued 3101 lovelace since the journey began (7271 in all, 4170 before it), expected exact user L2 fees 3100",
    );
  });
});
