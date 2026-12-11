import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { openAvailabilityOperationJournal } from "@al-ft/midgard-core/availability-operation-journal";
import * as SDK from "@al-ft/midgard-sdk/da";
import type { LucidEvolution, UTxO } from "@lucid-evolution/lucid";
import { afterEach, describe, expect, it, vi } from "vitest";

import { availabilityResponderTransactionOperation } from "../src/availability/factory.discover-availability-responder-challenges.js";
import { runPlainAvailabilityResponderOperation } from "../src/availability/plain-response-run.js";
import { type AvailabilityResponderAction } from "../src/availability/responder.js";
import { committeeL1Time } from "../src/l1/follower/l1-clock.js";
import {
  payload,
  withResponseDeadline,
} from "./helpers/availability-challenge.js";
import { l1ClockAt } from "./helpers/l1-clock.js";

/**
 * A plain responder whose observed tip trails its L1 clock by more than
 * 178 s: the interval ending at the deadline within the validator's 240 s
 * range would start past the tip, so it is anchored on the tip instead, and the publication is built and signed now rather than after the
 * next block. The builder hands back a real unsigned body and records the
 * interval it is given; signing rejects with a marker, so the run stops
 * exactly where signing starts.
 */
const { signingCompleted } = vi.hoisted(() => ({
  signingCompleted: vi.fn(async () => {
    throw new Error("signing reached");
  }),
}));

vi.mock("@al-ft/midgard-sdk/da", async (importOriginal) => {
  const actual = await importOriginal<typeof import("@al-ft/midgard-sdk/da")>();
  const { Effect } = await import("effect");
  const { CML } = await import("@lucid-evolution/lucid");
  return {
    ...actual,
    buildPublishDaAvailabilityChunkTxProgram: vi.fn(
      (_lucid: unknown, _deployment: unknown, input: { validTo: bigint }) =>
        Effect.succeed({
          tx: {
            toTransaction: () => ({
              body: () => {
                const body = CML.TransactionBody.new(
                  CML.TransactionInputList.new(),
                  CML.TransactionOutputList.new(),
                  0n,
                );
                // The exclusive TTL is the upper bound's slot.
                body.set_ttl((input.validTo - BigInt(ZERO_TIME)) / 1_000n);
                return body;
              },
            }),
            sign: { withWallet: () => ({ complete: signingCompleted }) },
          },
        }),
    ),
  };
});

const ZERO_TIME = 1_700_000_000_000;
const slotStart = (slot: number) => ZERO_TIME + slot * 1_000;
const TIP_SLOT = 10_000;
const TIP_MS = slotStart(TIP_SLOT);

const lucid = {
  config: () => ({
    slotConfig: { zeroTime: ZERO_TIME, zeroSlot: 0, slotLength: 1_000 },
    protocolParameters: { collateralPercentage: 150 },
  }),
  unixTimeToSlot: (ms: number) => Math.floor((ms - ZERO_TIME) / 1_000),
  slotToUnixTime: (slot: number) => slotStart(slot),
  wallet: () => ({ address: async () => "addr_test1responder" }),
  utxosAt: async (): Promise<UTxO[]> => [
    {
      txHash: "77".repeat(32),
      outputIndex: 0,
      address: "addr_test1responder",
      assets: { lovelace: 50_000_000n },
    },
  ],
} as unknown as LucidEvolution;

const deployment = {
  parameters: {
    max_publication_fee_lovelace: 500_000n,
    max_settlement_fee_lovelace: 500_000n,
    max_close_fee_lovelace: 1_000_000n,
  },
} as unknown as SDK.DaAvailabilityDeployment;

/** The follower tip at `TIP_SLOT`, observed `lagMs` ago on the monotonic clock. */
const clockAt = (lagMs: number) =>
  l1ClockAt({
    slotConfig: lucid.config().slotConfig!,
    tipSlot: TIP_SLOT,
    elapsedMs: lagMs,
  });

const publishOf = (deadlineMs: number): AvailabilityResponderAction => {
  const challenge = withResponseDeadline(deadlineMs);
  return {
    kind: "publish",
    challenge,
    tranche: challenge.tranches[0]!,
    publication: SDK.planDaAvailabilityPublications({
      commitment: challenge.record.datum.commitment,
      challengeAssetName: challenge.record.datum.challenge_asset_name,
      payload,
    })[0]!.publications[0]!,
  };
};

/** The interval the publication builder was last handed. */
const builtInterval = () => {
  const calls = vi.mocked(SDK.buildPublishDaAvailabilityChunkTxProgram).mock
    .calls;
  const input = calls[calls.length - 1]![2] as {
    validFrom: bigint;
    validTo: bigint;
  };
  return { validFrom: input.validFrom, validTo: input.validTo };
};

const dirs: string[] = [];
afterEach(() => {
  vi.useRealTimers();
  for (const dir of dirs.splice(0)) rmSync(dir, { recursive: true });
});

describe("a tip trailing the L1 clock anchors the publication window on it", () => {
  it.each([
    [179_000, 60_000],
    [200_000, 40_000],
    [236_000, 30_000],
  ])(
    "builds the publish with the tip %d ms behind the L1 clock and the deadline %d ms past it",
    async (lagMs, deadlineAfterMs) => {
      const deadlineMs = TIP_MS + lagMs + deadlineAfterMs;
      const { clock } = clockAt(lagMs);
      await availabilityResponderTransactionOperation(
        lucid,
        deployment,
        publishOf(deadlineMs),
        () => committeeL1Time(clock),
      ).build(new AbortController().signal);
      const { validFrom, validTo } = builtInterval();
      // The submit margin before the tip, and the longest range from it.
      expect(validFrom).toBe(BigInt(slotStart(TIP_SLOT - 2)));
      expect(validTo).toBe(BigInt(slotStart(TIP_SLOT - 2 + 240)));
      expect(validTo).toBeLessThanOrEqual(BigInt(deadlineMs) + 1n);
      // Still includable after the L1 clock's slot.
      expect(validTo).toBeGreaterThanOrEqual(BigInt(TIP_MS + lagMs + 2_000));
      expect(validTo - validFrom).toBeLessThanOrEqual(
        SDK.DA_AVAILABILITY_MAX_VALIDITY_RANGE_MS,
      );
    },
  );

  it("signs the publish now: a tip 200 s behind the L1 clock, the deadline 60 s ahead of it", async () => {
    const l1NowMs = TIP_MS + 200_000;
    const deadlineMs = l1NowMs + 60_000;
    const { clock } = clockAt(200_000);
    vi.useFakeTimers({ toFake: ["Date"] });
    vi.setSystemTime(l1NowMs);
    const dir = mkdtempSync(join(tmpdir(), "availability-lagging-tip-"));
    dirs.push(dir);
    const journal = openAvailabilityOperationJournal(join(dir, "ops.sqlite"));
    const context: SDK.DaAvailabilityOperationContext = {
      actor: "44".repeat(28),
      hubOraclePolicyId: "55".repeat(28),
      stateQueuePolicyId: "66".repeat(28),
      journal,
      minimumConfirmationDepth: 10,
      transactionLimits: {
        maxTxSize: 16_384,
        maxTxExMem: 14_000_000n,
        maxTxExSteps: 10_000_000_000n,
        coinsPerUtxoByte: 4310n,
        feeCeilings: {},
      },
      assertActuationCurrent: vi.fn(async () => {}),
      observe: vi.fn(async () => ({ status: "unknown" as const, reason: "-" })),
      submit: vi.fn(async () => "00".repeat(32)),
    };
    try {
      await expect(
        runPlainAvailabilityResponderOperation(
          context,
          lucid,
          deployment,
          publishOf(deadlineMs),
          clock,
        ),
      ).rejects.toThrow("signing reached");
      expect(
        SDK.buildPublishDaAvailabilityChunkTxProgram,
      ).toHaveBeenCalledOnce();
      expect(signingCompleted).toHaveBeenCalledOnce();
      expect(context.submit).not.toHaveBeenCalled();
      const { validFrom, validTo } = builtInterval();
      // Anchored on the tip, admissible there.
      expect(validFrom).toBe(BigInt(slotStart(TIP_SLOT - 2)));
      expect(validTo).toBe(BigInt(slotStart(TIP_SLOT - 2 + 240)));
      expect(validTo).toBeGreaterThan(BigInt(l1NowMs));
      expect(validTo).toBeLessThanOrEqual(BigInt(deadlineMs) + 1n);
      expect(validTo - validFrom).toBeLessThanOrEqual(
        SDK.DA_AVAILABILITY_MAX_VALIDITY_RANGE_MS,
      );
    } finally {
      journal.close();
    }
  });
});

/**
 * Promise mode anchors on a lagging tip only while the anchored TTL still
 * clears the adopted calibration's rule at the build stage's end, the wall
 * stepped as far as the drift bound allows; short of that the step stays
 * pending until the next block, as before, and never fails. The step builds
 * the response as the promise runtime does and checks its TTL on the adopted
 * network clock, whose upper bound (the wall plus the adopted skew) is the
 * L1 clock's now, `lagMs` past the tip. With the adopted minimum of 50
 * slots and the 3 s propagation, 2 s stage and 2 s drift allowances the
 * room is 58 slots, so the anchored TTL (238 slots past the tip) is taken
 * up to a lag of 180 s. Up to 178 s the lookahead's interval is admissible
 * at the tip and is not anchored.
 */
