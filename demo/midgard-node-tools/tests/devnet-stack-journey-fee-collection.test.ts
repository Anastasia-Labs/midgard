import { deriveBridgedL1PolicyId } from "@al-ft/midgard-core/bridged-assets";
import { afterEach, describe, expect, it } from "vitest";

import { loadFurtherNodes } from "../src/devnet-stack/further-nodes.js";
import {
  LIBP2P_IDENTITIES,
  WALLET_ROLES,
  walletInfo,
} from "../src/devnet-stack/identities.js";
import {
  Journey,
  runOperatorL2FeeCollection,
} from "../src/devnet-stack/journey.js";
import { makeLayout, type RunEnv } from "../src/devnet-stack/layout.js";
import {
  type HubOracleOneShot,
  nodeEnvironment,
} from "../src/devnet-stack/node-env.js";
import { FLOAT_TARGET_LOVELACE } from "../src/devnet-stack/reserve-float.js";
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
const TOKEN_POLICY = "ab".repeat(28);
const TOKEN_NAME = "74414c504841"; // tALPHA

const seedJournalActivity = (
  journey: ReturnType<typeof makeJourney>["journey"],
) => {
  journey.journal.set("deposit:A1", {
    user: "userA",
    value: { lovelace: "2000000000" },
    txHash: "d1",
    eventId: "e1",
  });
  journey.journal.set("deposit:B1", {
    user: "userB",
    value: { lovelace: "1500000000" },
    txHash: "d2",
    eventId: "e2",
  });
  journey.journal.set("deposit:C1", {
    user: "userC",
    value: { lovelace: "1000000000" },
    txHash: "d3",
    eventId: "e3",
  });
  journey.journal.set("transfer:T1", {
    from: "userA",
    to: "userB",
    value: { lovelace: "100000000" },
    txId: "t1",
    selectedInputs: ["e1#0"],
  });
  journey.journal.set("transfer:T2", {
    from: "userB",
    to: "userC",
    value: { lovelace: "50000000" },
    txId: "t2",
    selectedInputs: ["e2#0"],
  });
  journey.journal.set("transfer:T3", {
    from: "userC",
    to: "userA",
    value: { lovelace: "30000000" },
    txId: "t3",
    selectedInputs: ["e3#0"],
  });
};

const utxosResponse = (lovelace: bigint) => ({
  utxos: [
    {
      txHash: "aa".repeat(32),
      outputIndex: 0,
      assets: { lovelace: lovelace.toString() },
    },
  ],
});

const inspectBody = (
  accounts: readonly {
    keyHash: string;
    accruedLovelace: string;
    minAdaLovelace: string;
  }[],
  rootPresent = true,
) => ({
  feeAccounts: {
    rootPresent,
    rootLovelace: "1500000",
    totalAccruedLovelace: accounts
      .reduce((sum, a) => sum + BigInt(a.accruedLovelace), 0n)
      .toString(),
    totalLockedMinAdaLovelace: accounts
      .reduce((sum, a) => sum + BigInt(a.minAdaLovelace), 0n)
      .toString(),
    accounts,
  },
});

// Holdings after the three transfers, minus each sender's fee.
const userBalances = [
  () => exited(0, utxosResponse(1_930_000_000n - 3_100n)),
  () => exited(0, utxosResponse(1_550_000_000n - 3_200n)),
  () => exited(0, utxosResponse(1_020_000_000n - 3_300n)),
];

const inspectAccount = (keyHash: string, accrued: bigint) => () =>
  exited(
    0,
    inspectBody([
      {
        keyHash,
        accruedLovelace: accrued.toString(),
        minAdaLovelace: "1500000",
      },
    ]),
  );

const kupoReserve = (lovelace: bigint, tokenQty: bigint) =>
  json(200, [
    {
      value: {
        coins: lovelace.toString(),
        assets: { [`${TOKEN_POLICY}.${TOKEN_NAME}`]: tokenQty.toString() },
      },
    },
  ]);

describe("devnet-stack operator L2 fee collection phase", () => {
  it("verifies exact L2 fee conservation, claims fees preserving reserve tokens, and closes the empty account", async () => {
    const context = fakeContext();
    const { journey: helper } = makeJourney(context);
    const operatorKeyHash = helper.operatorPaymentKeyHash();
    // Total fees paid across T1 (3_100), T2 (3_200), T3 (3_300) = 9_600 lovelace.
    const expectedFees = 9_600n;
    const reserveBeforeAda = 10_000_000_000n;

    const cli = scriptedCli(
      ...userBalances,
      inspectAccount(operatorKeyHash, expectedFees),
      // First claim attempt sees an in-flight intent and retries cleanly.
      () =>
        exited(0, {
          status: "skipped_in_flight",
          operatorKeyHash,
          accruedLovelace: expectedFees.toString(),
        }),
      () =>
        exited(0, {
          status: "claimed",
          operatorKeyHash,
          claimedLovelace: expectedFees.toString(),
          txHash: "claimtx1",
        }),
      // First post-claim inspect still sees pre-claim balance; second sees 0.
      inspectAccount(operatorKeyHash, expectedFees),
      inspectAccount(operatorKeyHash, 0n),
      () =>
        exited(0, {
          status: "closed",
          operatorKeyHash,
          txHash: "closetx1",
        }),
      () => exited(0, inspectBody([])),
    );

    const kupoAnswers = [
      kupoReserve(reserveBeforeAda, 10_000n),
      // First post-claim poll before Kupo indexes the claim tx -> retries.
      kupoReserve(reserveBeforeAda, 10_000n),
      // Post-claim: exact debit & 100% native token preservation.
      kupoReserve(reserveBeforeAda - expectedFees, 10_000n),
    ];
    const { journey } = makeJourney(context, {
      runCli: cli.runCli,
      fetch: (async () => kupoAnswers.shift()!) as unknown as typeof fetch,
      reserveAddress: RESERVE_ADDRESS,
    });
    seedJournalActivity(journey);

    await runOperatorL2FeeCollection(journey);
    expect(cli.calls.map((c) => c.args[0])).toEqual([
      "utxos",
      "utxos",
      "utxos",
      "inspect",
      "claim-l2-fees",
      "claim-l2-fees",
      "inspect",
      "inspect",
      "close-fee-account",
      "inspect",
    ]);
    expect(
      journey.journal.get(`fee-accounts:claimed:${operatorKeyHash}`),
    ).toEqual({
      txHash: "claimtx1",
      claimedLovelace: "9600",
    });
    expect(
      journey.journal.get(`fee-accounts:closed:${operatorKeyHash}`),
    ).toEqual({
      txHash: "closetx1",
    });
  });

  it("claims each producing operator's share when the primary earned nothing", async () => {
    const context = fakeContext();
    const accounts = loadFurtherNodes(context.layout, {
      count: 2,
      runFunded: false,
    }).map(({ seeds, node }) => ({
      keyHash: walletInfo(seeds.operator).paymentKeyHash,
      accruedLovelace: node === 2 ? "3100" : "6500",
      minAdaLovelace: "1500000",
    }));
    const cli = scriptedCli(
      ...userBalances,
      () => exited(0, inspectBody(accounts)),
      ...accounts.flatMap(({ keyHash, accruedLovelace }, index) => [
        () =>
          exited(0, {
            status: "claimed",
            operatorKeyHash: keyHash,
            claimedLovelace: accruedLovelace,
            txHash: "claim-" + keyHash,
          }),
        () =>
          exited(
            0,
            inspectBody(
              accounts.map((account, i) =>
                i <= index ? { ...account, accruedLovelace: "0" } : account,
              ),
            ),
          ),
      ]),
      ...accounts.flatMap(({ keyHash }, index) => [
        () =>
          exited(0, {
            status: "closed",
            operatorKeyHash: keyHash,
            txHash: "close-" + keyHash,
          }),
        () =>
          exited(
            0,
            inspectBody(
              accounts
                .slice(index + 1)
                .map((account) => ({ ...account, accruedLovelace: "0" })),
            ),
          ),
      ]),
    );
    // The reserve index can still show just the first claim.
    const reserves = [
      10_000_000_000n,
      10_000_000_000n - 3100n,
      10_000_000_000n - 9_600n,
    ];
    const { journey } = makeJourney(context, {
      runCli: cli.runCli,
      fetch: async () => kupoReserve(reserves.shift()!, 10_000n),
      reserveAddress: RESERVE_ADDRESS,
    });
    seedJournalActivity(journey);
    await runOperatorL2FeeCollection(journey);
    expect(
      cli.calls
        .filter((call) => call.operatorNode !== undefined)
        .map((call) => [call.args[0], call.operatorNode]),
    ).toEqual([
      ["claim-l2-fees", 2],
      ["claim-l2-fees", 3],
      ["close-fee-account", 2],
      ["close-fee-account", 3],
    ]);
    expect(reserves).toHaveLength(0);
  });

  it("resumes cleanly from journaled pre-claim snapshot and tolerates a concurrent pure-ADA reserve float top-up", async () => {
    const context = fakeContext();
    const { journey: helper } = makeJourney(context);
    const operatorKeyHash = helper.operatorPaymentKeyHash();
    const expectedFees = 9_600n;
    const reserveBeforeAda = 10_000_000_000n;

    const cli = scriptedCli(
      () =>
        exited(0, {
          status: "skipped_no_accrued_fees",
          operatorKeyHash,
          accruedLovelace: "0",
        }),
      inspectAccount(operatorKeyHash, 0n),
      inspectAccount(operatorKeyHash, 0n),
      () => exited(0, { status: "skipped_no_fee_account", operatorKeyHash }),
      () => exited(0, inspectBody([])),
    );
    const kupoAnswers = [
      // Claim debit + concurrent pure-ADA FLOAT_TARGET_LOVELACE top-up.
      kupoReserve(
        reserveBeforeAda - expectedFees + FLOAT_TARGET_LOVELACE,
        10_000n,
      ),
    ];
    const { journey } = makeJourney(context, {
      runCli: cli.runCli,
      fetch: (async () => kupoAnswers.shift()!) as unknown as typeof fetch,
      reserveAddress: RESERVE_ADDRESS,
    });
    // Simulate resuming after an interrupted claim-l2-fees attempt.
    journey.journal.set("fee-accounts:before-claim", {
      feesByOperator: { [operatorKeyHash]: expectedFees.toString() },
      reserveBefore: {
        lovelace: reserveBeforeAda.toString(),
        [`${TOKEN_POLICY}${TOKEN_NAME}`]: "10000",
      },
    });

    await runOperatorL2FeeCollection(journey);
    expect(
      journey.journal.get(`fee-accounts:claimed:${operatorKeyHash}`),
    ).toEqual({
      txHash: "confirmed-before-resume",
      claimedLovelace: "9600",
    });
    expect(
      journey.journal.get(`fee-accounts:closed:${operatorKeyHash}`),
    ).toEqual({
      txHash: "closed-before-resume",
    });
  });

  it("refuses to claim when accrual differs from users' actual fees", async () => {
    const context = fakeContext();
    const { journey } = makeJourney(context, {
      runCli: scriptedCli(
        ...userBalances,
        inspectAccount(
          walletInfo(context.identities.seeds.operator).paymentKeyHash,
          9599n,
        ),
      ).runCli,
      reserveAddress: RESERVE_ADDRESS,
    });
    seedJournalActivity(journey);
    await expect(runOperatorL2FeeCollection(journey)).rejects.toThrow(
      "accrued 9599 lovelace since the journey began (9599 in all, 0 before it), expected exact user L2 fees 9600",
    );
  });

  it.each([
    [9600n, 9999n, /native tokens changed/u],
    [9601n, 10000n, /L1 reserve lovelace after ClaimL2Fees/u],
  ] as const)(
    "rejects a reserve debit of %s leaving %s tokens",
    async (debit, tokens, error) => {
      const context = fakeContext();
      const key = walletInfo(context.identities.seeds.operator).paymentKeyHash;
      const { journey } = makeJourney(context, {
        runCli: scriptedCli(inspectAccount(key, 0n)).runCli,
        fetch: async () => kupoReserve(10_000_000_000n - debit, tokens),
        reserveAddress: RESERVE_ADDRESS,
      });
      journey.journal.set("fee-accounts:before-claim", {
        feesByOperator: { [key]: "9600" },
        reserveBefore: {
          lovelace: "10000000000",
          [`${TOKEN_POLICY}${TOKEN_NAME}`]: "10000",
        },
      });
      journey.journal.set(`fee-accounts:claimed:${key}`, {
        txHash: "claimtx",
        claimedLovelace: "9600",
      });
      await expect(runOperatorL2FeeCollection(journey)).rejects.toThrow(error);
    },
  );

  it("configures non-zero MIN_FEE_A and MIN_FEE_B in devnet nodeEnvironment", () => {
    const context = fakeContext();
    const layout = makeLayout(context.layout.nodeRoot);
    const run = context.run as RunEnv;
    const identities = {
      schemaVersion: "midgard-devnet-identities-v1" as const,
      seeds: Object.fromEntries(
        WALLET_ROLES.map((r) => [r, `seed-${r}`]),
      ) as Record<(typeof WALLET_ROLES)[number], string>,
      libp2p: Object.fromEntries(
        LIBP2P_IDENTITIES.map((id) => [id, "00".repeat(32)]),
      ) as Record<(typeof LIBP2P_IDENTITIES)[number], string>,
      adminApiKey: "k",
      publicReaderPassword: "r",
    };
    const base = {
      layout,
      run,
      identities,
      artifacts: {
        nativeOwnerBinary: "/bin/o",
        nativeOwnerSha256: "h",
        transportBinary: "/bin/c",
      },
      oneShot: { txHash: "00".repeat(32), outputIndex: 0 },
      l1Origin: { slot: 1, blockHash: "11".repeat(32) },
    };
    for (const role of ["command", "listen"] as const) {
      const env = nodeEnvironment({ ...base, role });
      expect(env.MIN_FEE_A).toBe("10");
      expect(env.MIN_FEE_B).toBe("10");
    }
  });

  it("unbridges L2 native tokens in waitPaidOut and accepts retention-pruned consumed deposits in waitCredited", async () => {
    const context = fakeContext();
    const bridgedUnit = `${deriveBridgedL1PolicyId(TOKEN_POLICY)}${TOKEN_NAME}`;
    const responses = [
      json(200, { status: "settled" }),
      kupoReserve(9_000_000n, 500n),
      json(200, { status: "consumed", projectedHeaderHash: null }),
    ];
    const journey = new Journey(
      context,
      {} as HubOracleOneShot,
      [
        {
          label: "tALPHA",
          policyId: TOKEN_POLICY,
          assetNameHex: TOKEN_NAME,
        },
      ],
      {
        sleep: async () => {},
        pollMs: 0,
        log: () => {},
        fetch: (async () => responses.shift()!) as unknown as typeof fetch,
      },
    );
    await journey.waitPaidOut({
      user: "userA",
      l2OutRef: "aa#0",
      l1Address: "addr_test1",
      txHash: "w1",
      withdrawalEventId: "we1",
      l2Value: { lovelace: "9000000", [bridgedUnit]: "500" },
    });
    await expect(
      journey.waitCredited({
        user: "userA",
        value: { lovelace: "9000000" },
        txHash: "d1",
        eventId: "e1",
      }),
    ).resolves.toMatchObject({ status: "consumed", projectedHeaderHash: null });
  });
});
