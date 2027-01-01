import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { openAvailabilityOperationJournal } from "@al-ft/midgard-core/availability-operation-journal";
import * as SDK from "@al-ft/midgard-sdk/da";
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
import {
  responderContext,
  responderDeployment as deployment,
  responderLucid,
} from "./helpers/plain-responder.js";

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

const lucid = responderLucid(ZERO_TIME);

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
    const context = responderContext(journal);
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
