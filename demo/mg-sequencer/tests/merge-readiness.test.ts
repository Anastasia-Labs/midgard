import * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

const PUBLISHED = {
  Published: { terminal_commitment: "22".repeat(32) },
} satisfies SDK.DaAvailabilityChallengeStatus;
const UNCHALLENGED: SDK.DaAvailabilityChallengeStatus | null = null;
const CHALLENGED = {
  Challenged: {
    challenge_asset_name: "44".repeat(32),
  },
} satisfies SDK.DaAvailabilityChallengeStatus;

import {
  classifyOldestQueuedBlockCandidateReadiness,
  classifyOldestQueuedBlockReadiness,
  mergeCandidateIdentity,
  mergeSubmitValidityEvidence,
  planMergeLocalLedgerGate,
  planMergePreflight,
} from "../src/transactions/state-queue/merge-readiness.js";

describe("merge readiness planner", () => {
  it("reports no_queued_block when the queue is empty", () => {
    expect(planMergePreflight({ queueLength: 0 })).toEqual({
      status: "no_queued_block",
      reason: "queue_length=0",
      queueLength: 0,
    });
  });

  it("is ready for any non-empty queue without a minimum queue-length threshold", () => {
    for (const queueLength of [1, 2, 7, 8, 15_000]) {
      expect(planMergePreflight({ queueLength })).toEqual({
        status: "ready",
        reason: `queue_length=${queueLength.toString()}`,
        queueLength,
      });
    }
  });

  it("classifies oldest-block DA challenge and maturity as hard checks", () => {
    expect(
      classifyOldestQueuedBlockReadiness({
        provenFraud: null,
        headerHash: "11".repeat(28),
        currentDaChallenge: CHALLENGED,
        readyAfterUnixTime: 200,
        nowUnixTime: 250,
      }),
    ).toMatchObject({
      status: "skipped_oldest_block_challenged",
    });
    expect(
      classifyOldestQueuedBlockReadiness({
        provenFraud: null,
        headerHash: "11".repeat(28),
        currentDaChallenge: UNCHALLENGED,
        readyAfterUnixTime: 300,
        nowUnixTime: 300,
      }),
    ).toMatchObject({
      status: "ready",
    });
    expect(
      classifyOldestQueuedBlockReadiness({
        provenFraud: null,
        headerHash: "11".repeat(28),
        currentDaChallenge: PUBLISHED,
        readyAfterUnixTime: 300,
        nowUnixTime: 250,
      }),
    ).toMatchObject({
      status: "skipped_oldest_block_not_mature",
    });
    expect(
      classifyOldestQueuedBlockReadiness({
        provenFraud: null,
        headerHash: "11".repeat(28),
        currentDaChallenge: PUBLISHED,
        readyAfterUnixTime: 300,
        nowUnixTime: 300,
      }),
    ).toMatchObject({
      status: "ready",
    });
  });

  it("reports completed fraud even when DA and maturity permit merge", () => {
    const proof = "00000001" + "11".repeat(28);
    for (const currentDaChallenge of [UNCHALLENGED, PUBLISHED, CHALLENGED]) {
      expect(
        classifyOldestQueuedBlockReadiness({
          headerHash: "11".repeat(28),
          currentDaChallenge,
          provenFraud: proof,
          readyAfterUnixTime: 300,
          nowUnixTime: 400,
        }),
      ).toMatchObject({
        status: "skipped_oldest_block_proven_fraud",
        reason: expect.stringContaining(
          `proof=${proof},state_correction_required=true`,
        ),
      });
    }
  });

  it("derives a stable merge candidate identity from semantic readiness evidence", () => {
    const baseIdentityInput = {
      provenFraud: null,
      firstBlockOutRef: `${"aa".repeat(32)}#0`,
      headerHash: "11".repeat(28),
      currentDaChallenge: PUBLISHED,
      readyAfterUnixTime: 300,
    };

    expect(mergeCandidateIdentity(baseIdentityInput)).toBe(
      [
        baseIdentityInput.firstBlockOutRef,
        baseIdentityInput.headerHash,
        "unmarked",
        `Published:${PUBLISHED.Published.terminal_commitment}`,
        baseIdentityInput.readyAfterUnixTime.toString(),
      ].join("|"),
    );

    const variants = [
      { firstBlockOutRef: `${"bb".repeat(32)}#0` },
      { headerHash: "44".repeat(28) },
      { currentDaChallenge: UNCHALLENGED },
      {
        currentDaChallenge: {
          Published: { terminal_commitment: "66".repeat(32) },
        } satisfies SDK.DaAvailabilityChallengeStatus,
      },
      { readyAfterUnixTime: 301 },
      { provenFraud: "00000001" + "11".repeat(28) },
    ];
    for (const variant of variants) {
      expect(
        mergeCandidateIdentity({
          ...baseIdentityInput,
          ...variant,
        }),
      ).not.toBe(mergeCandidateIdentity(baseIdentityInput));
    }
  });

  it("carries candidate identity and validity evidence with semantic readiness", () => {
    expect(
      classifyOldestQueuedBlockCandidateReadiness({
        provenFraud: null,
        firstBlockOutRef: `${"aa".repeat(32)}#0`,
        headerHash: "11".repeat(28),
        currentDaChallenge: PUBLISHED,
        validFromUnixTime: 280,
        readyAfterUnixTime: 300,
        nowUnixTime: 250,
      }),
    ).toMatchObject({
      status: "skipped_oldest_block_not_mature",
      firstBlockOutRef: `${"aa".repeat(32)}#0`,
      candidateIdentity: [
        `${"aa".repeat(32)}#0`,
        "11".repeat(28),
        "unmarked",
        `Published:${PUBLISHED.Published.terminal_commitment}`,
        "300",
      ].join("|"),
      validFromUnixTime: 280,
      readyAfterUnixTime: 300,
      nowUnixTime: 250,
    });
  });

  it("retry-laters before volatile merge inputs when local ledger lags validFrom plus buffer", () => {
    expect(
      planMergeLocalLedgerGate({
        validFromSlot: 126544954,
        localLedgerSlot: 126544938,
        maxWaitMs: 10_000,
      }),
    ).toMatchObject({
      status: "retry_later",
      targetSlot: 126544956,
      deltaSlots: 18,
      waitMs: 18_000,
    });
  });

  it("carries raw not-due submit timing evidence when dependency keys are provided", () => {
    const decision = planMergeLocalLedgerGate({
      validFromSlot: 126544954,
      localLedgerSlot: 126544938,
      maxWaitMs: 10_000,
      dependencyKey: "merge:header:126544954",
      invalidationKey: "merge:header:126544954",
    });

    expect(decision).toMatchObject({
      status: "retry_later",
      submitTimingNotDuePlan: {
        status: "not_due",
        callerLabel: "merge",
        currentSlot: 126544938,
        targetSlot: 126544956,
        waitMs: 18_000,
        slotSource: "test",
        dependencyKey: "merge:header:126544954",
        invalidationKey: "merge:header:126544954",
      },
    });
  });

  it("retry-laters every positive local-ledger wait in no-inline mode", () => {
    const evidence = mergeSubmitValidityEvidence({
      headerHash: "11".repeat(28),
      candidateIdentity: "candidate-a",
      validFromSlot: 126544954,
    });

    const decision = planMergeLocalLedgerGate({
      validFromSlot: evidence.validFromSlot,
      localLedgerSlot: 126544955,
      maxWaitMs: 120_000,
      inlineWaitPolicy: "defer_positive_wait",
      dependencyKey: evidence.dependencyKey,
      invalidationKey: evidence.invalidationKey,
    });

    expect(decision).toMatchObject({
      status: "retry_later",
      targetSlot: 126544956,
      deltaSlots: 1,
      waitMs: 1_000,
      submitTimingNotDuePlan: {
        status: "not_due",
        reason: "inline_wait_policy=defer_positive_wait,wait_ms=1000",
        dependencyKey: evidence.dependencyKey,
        invalidationKey: evidence.invalidationKey,
      },
    });
  });

  it("derives merge submit-validity evidence from candidate identity and slots", () => {
    expect(
      mergeSubmitValidityEvidence({
        headerHash: "11".repeat(28),
        candidateIdentity: "candidate-a",
        validFromSlot: 126544954,
      }),
    ).toEqual({
      key: "merge:candidate-a:126544954:126544956",
      dependencyKey: "merge:candidate-a:126544954:126544956",
      invalidationKey: "merge:candidate-a:126544954:126544956",
      headerHash: "11".repeat(28),
      validFromSlot: 126544954,
      targetSlot: 126544956,
      candidateIdentity: "candidate-a",
    });
  });

  it("allows merge pre-build once the local submit ledger reaches the margin", () => {
    expect(
      planMergeLocalLedgerGate({
        validFromSlot: 126544954,
        localLedgerSlot: 126544956,
        maxWaitMs: 10_000,
      }),
    ).toMatchObject({
      status: "ready",
      targetSlot: 126544956,
      deltaSlots: 0,
      waitMs: 0,
    });
  });
});
