import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { openAvailabilityOperationJournal } from "@al-ft/midgard-core/availability-operation-journal";
import * as SDK from "@al-ft/midgard-sdk/da";
import { afterEach, describe, expect, it, vi } from "vitest";

import { runPlainAvailabilityResponderOperation } from "../src/availability/plain-response-run.js";
import type { AvailabilityResponderAction } from "../src/availability/responder.js";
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
 * The plain responder's deadline is decided on the committee's L1 clock
 * only: a wall clock ahead of it cannot refuse a publication the L1 clock
 * still admits. The builder hands back a real unsigned body, and signing
 * rejects with a marker, so the run stops exactly where signing starts.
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
    buildPublishDaAvailabilityChunkTxProgram: vi.fn(() =>
      Effect.succeed({
        tx: {
          toTransaction: () => ({
            body: () =>
              CML.TransactionBody.new(
                CML.TransactionInputList.new(),
                CML.TransactionOutputList.new(),
                0n,
              ),
          }),
          sign: { withWallet: () => ({ complete: signingCompleted }) },
        },
      }),
    ),
  };
});

const ZERO_TIME = 1_700_000_000_000;
const TIP_SLOT = 10_000;
const TIP_MS = ZERO_TIME + TIP_SLOT * 1_000;

const lucid = responderLucid(ZERO_TIME);

const dirs: string[] = [];
afterEach(() => {
  vi.useRealTimers();
  for (const dir of dirs.splice(0)) rmSync(dir, { recursive: true });
});

describe("plain responder deadline with the wall clock ahead of L1", () => {
  it("builds the publication and reaches signing with the wall 30 s ahead and the deadline 10 s ahead on L1", async () => {
    // L1 "now" is the tip plus 5 s; the deadline is 10 s past it.
    const { clock } = l1ClockAt({
      slotConfig: lucid.config().slotConfig!,
      tipSlot: TIP_SLOT,
      elapsedMs: 5_000,
    });
    const l1NowMs = TIP_MS + 5_000;
    const challenge = withResponseDeadline(l1NowMs + 10_000);
    const action: AvailabilityResponderAction = {
      kind: "publish",
      challenge,
      tranche: challenge.tranches[0]!,
      publication: SDK.planDaAvailabilityPublications({
        commitment: challenge.record.datum.commitment,
        challengeAssetName: challenge.record.datum.challenge_asset_name,
        payload,
      })[0]!.publications[0]!,
    };
    // The wall clock is 30 s ahead of L1: 20 s past the deadline.
    vi.useFakeTimers({ toFake: ["Date"] });
    vi.setSystemTime(l1NowMs + 30_000);
    const dir = mkdtempSync(join(tmpdir(), "availability-wall-ahead-"));
    dirs.push(dir);
    const journal = openAvailabilityOperationJournal(join(dir, "ops.sqlite"));
    const context = responderContext(journal);
    try {
      await expect(
        runPlainAvailabilityResponderOperation(
          context,
          lucid,
          deployment,
          action,
          clock,
        ),
      ).rejects.toThrow("signing reached");
      expect(
        SDK.buildPublishDaAvailabilityChunkTxProgram,
      ).toHaveBeenCalledOnce();
      expect(signingCompleted).toHaveBeenCalledOnce();
      expect(context.submit).not.toHaveBeenCalled();
    } finally {
      journal.close();
    }
  });
});
