import { deriveBridgedL1PolicyId } from "@al-ft/midgard-core/bridged-assets";
import { afterEach, describe, expect, it } from "vitest";

import {
  LIBP2P_IDENTITIES,
  WALLET_ROLES,
} from "../src/devnet-stack/identities.js";
import {
  FatalJourneyError,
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
      () => exited(0, utxosResponse(1_930_000_000n - 3_100n)), // userA
      () => exited(0, utxosResponse(1_550_000_000n - 3_200n)), // userB
      () => exited(0, utxosResponse(1_020_000_000n - 3_300n)), // userC
      () =>
        exited(
          0,
          inspectBody([
            {
              keyHash: operatorKeyHash,
              accruedLovelace: expectedFees.toString(),
              minAdaLovelace: "1500000",
            },
          ]),
        ),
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
      () =>
        exited(
          0,
          inspectBody([
            {
              keyHash: operatorKeyHash,
              accruedLovelace: expectedFees.toString(),
              minAdaLovelace: "1500000",
            },
          ]),
        ),
      () =>
        exited(
          0,
          inspectBody([
            {
              keyHash: operatorKeyHash,
              accruedLovelace: "0",
              minAdaLovelace: "1500000",
            },
          ]),
        ),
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
    expect(journey.journal.get("fee-accounts:claimed")).toEqual({
      txHash: "claimtx1",
      claimedLovelace: "9600",
    });
    expect(journey.journal.get("fee-accounts:closed")).toEqual({
      txHash: "closetx1",
    });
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
      () =>
        exited(
          0,
          inspectBody([
            {
              keyHash: operatorKeyHash,
              accruedLovelace: "0",
              minAdaLovelace: "1500000",
            },
          ]),
        ),
      () =>
        exited(
          0,
          inspectBody([
            {
              keyHash: operatorKeyHash,
              accruedLovelace: "0",
              minAdaLovelace: "1500000",
            },
          ]),
        ),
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
      expectedFees: expectedFees.toString(),
      reserveBefore: {
        lovelace: reserveBeforeAda.toString(),
        [`${TOKEN_POLICY}${TOKEN_NAME}`]: "10000",
      },
    });

    await runOperatorL2FeeCollection(journey);
    expect(journey.journal.get("fee-accounts:claimed")).toEqual({
      txHash: "confirmed-before-resume",
      claimedLovelace: "9600",
    });
    expect(journey.journal.get("fee-accounts:closed")).toEqual({
      txHash: "closed-before-resume",
    });
  });

  it("fails immediately when accrued fees disagree with L2 fees paid or reserve native tokens change", async () => {
    // 1. Accrued lovelace mismatch.
    const ctx1 = fakeContext();
    const opHash1 = makeJourney(ctx1).journey.operatorPaymentKeyHash();
    const cli1 = scriptedCli(
      () => exited(0, utxosResponse(1_930_000_000n - 3_100n)),
      () => exited(0, utxosResponse(1_550_000_000n - 3_200n)),
      () => exited(0, utxosResponse(1_020_000_000n - 3_300n)),
      () =>
        exited(
          0,
          inspectBody([
            {
              keyHash: opHash1,
              accruedLovelace: "9599",
              minAdaLovelace: "1500000",
            },
          ]),
        ),
    );
    const j1 = makeJourney(ctx1, {
      runCli: cli1.runCli,
      reserveAddress: RESERVE_ADDRESS,
    }).journey;
    seedJournalActivity(j1);
    await expect(runOperatorL2FeeCollection(j1)).rejects.toThrow(
      FatalJourneyError,
    );

    // 2. Native token leak during ClaimL2Fees.
    const ctx2 = fakeContext();
    const opHash2 = makeJourney(ctx2).journey.operatorPaymentKeyHash();
    const cli2 = scriptedCli(() =>
      exited(
        0,
        inspectBody([
          {
            keyHash: opHash2,
            accruedLovelace: "0",
            minAdaLovelace: "1500000",
          },
        ]),
      ),
    );
    const j2 = makeJourney(ctx2, {
      runCli: cli2.runCli,
      fetch: (async () =>
        kupoReserve(
          10_000_000_000n - 9_600n,
          9_999n,
        )) as unknown as typeof fetch,
      reserveAddress: RESERVE_ADDRESS,
    }).journey;
    j2.journal.set("fee-accounts:before-claim", {
      expectedFees: "9600",
      reserveBefore: {
        lovelace: "10000000000",
        [`${TOKEN_POLICY}${TOKEN_NAME}`]: "10000",
      },
    });
    j2.journal.set("fee-accounts:claimed", {
      txHash: "claimtx",
      claimedLovelace: "9600",
    });
    await expect(runOperatorL2FeeCollection(j2)).rejects.toThrow(
      /native tokens changed/u,
    );

    // 3. Reserve ADA over-drain during ClaimL2Fees.
    const ctx3 = fakeContext();
    const opHash3 = makeJourney(ctx3).journey.operatorPaymentKeyHash();
    const cli3 = scriptedCli(() =>
      exited(
        0,
        inspectBody([
          {
            keyHash: opHash3,
            accruedLovelace: "0",
            minAdaLovelace: "1500000",
          },
        ]),
      ),
    );
    const j3 = makeJourney(ctx3, {
      runCli: cli3.runCli,
      fetch: (async () =>
        kupoReserve(
          10_000_000_000n - 9_601n,
          10_000n,
        )) as unknown as typeof fetch,
      reserveAddress: RESERVE_ADDRESS,
    }).journey;
    j3.journal.set("fee-accounts:before-claim", {
      expectedFees: "9600",
      reserveBefore: {
        lovelace: "10000000000",
        [`${TOKEN_POLICY}${TOKEN_NAME}`]: "10000",
      },
    });
    j3.journal.set("fee-accounts:claimed", {
      txHash: "claimtx",
      claimedLovelace: "9600",
    });
    await expect(runOperatorL2FeeCollection(j3)).rejects.toThrow(
      /L1 reserve lovelace after ClaimL2Fees/u,
    );
  });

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
