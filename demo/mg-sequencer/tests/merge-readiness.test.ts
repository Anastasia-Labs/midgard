import * as SDK from "@al-ft/midgard-sdk/core";
import {
  CML,
  Emulator,
  generateEmulatorAccount,
  getAddressDetails,
  Lucid,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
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
  mergeMaturityWindow,
  mergeSubmitValidityEvidence,
  planMergeLocalLedgerGate,
  planMergePreflight,
  PRODUCER_MERGE_PRIORITY_DURATION_MS,
  STATE_QUEUE_MATURITY_DURATION_MS,
} from "../src/transactions/state-queue/merge-readiness.js";
import {
  canSignForPaymentKeyHash,
  selectNodeWallet,
  signOverWalletView,
} from "../src/transactions/utils.wallet-view.js";
import { withoutFollowerJournal } from "./helpers/intent-journal.js";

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

  it("offsets merge maturity by the producer-priority window for non-producers", () => {
    const lucid = {
      slotToUnixTime: (slot: number) => slot * 1_000,
      unixTimeToSlot: (unixTime: number) => Math.floor(unixTime / 1_000),
    } as never;
    const blockTimeMs = 500_000;
    const producerWindow = mergeMaturityWindow(lucid, blockTimeMs, {
      isBlockProducer: true,
    });
    const nonProducerWindow = mergeMaturityWindow(lucid, blockTimeMs, {
      isBlockProducer: false,
    });
    expect(producerWindow.validFromUnixTime).toBe(
      blockTimeMs + STATE_QUEUE_MATURITY_DURATION_MS,
    );
    expect(nonProducerWindow.validFromUnixTime).toBe(
      producerWindow.validFromUnixTime + PRODUCER_MERGE_PRIORITY_DURATION_MS,
    );
    expect(nonProducerWindow.readyAfterUnixTime).toBe(
      producerWindow.readyAfterUnixTime + PRODUCER_MERGE_PRIORITY_DURATION_MS,
    );
  });

  it("co-signs required_signers with extraPaymentSignerSeed on a distinct merge wallet without reading operator UTxOs", async () => {
    const operatorAccount = generateEmulatorAccount({ lovelace: 20_000_000n });
    const mergeAccount = generateEmulatorAccount({ lovelace: 20_000_000n });
    const emulator = new Emulator([operatorAccount, mergeAccount]);
    const mergeLucid = await Lucid(emulator, "Custom");
    selectNodeWallet(mergeLucid, mergeAccount.seedPhrase, {
      extraPaymentSignerSeed: operatorAccount.seedPhrase,
    });
    const operatorKeyHash = getAddressDetails(operatorAccount.address)
      .paymentCredential!.hash;
    const mergeKeyHash = getAddressDetails(mergeAccount.address)
      .paymentCredential!.hash;

    expect(
      Effect.runSync(canSignForPaymentKeyHash(mergeLucid, operatorKeyHash)),
    ).toBe(true);
    expect(
      Effect.runSync(canSignForPaymentKeyHash(mergeLucid, "22".repeat(28))),
    ).toBe(false);

    const unsigned = await mergeLucid
      .newTx()
      .pay.ToAddress(mergeAccount.address, { lovelace: 2_000_000n })
      .addSignerKey(operatorKeyHash)
      .complete();
    const signedBuilder = await Effect.runPromise(
      signOverWalletView(mergeLucid, unsigned).pipe(withoutFollowerJournal),
    );
    const signed = await signedBuilder.complete();
    const witnesses = CML.Transaction.from_cbor_hex(signed.toCBOR())
      .witness_set()
      .vkeywitnesses();
    const signerHashes = new Set<string>();
    for (let i = 0; i < (witnesses?.len() ?? 0); i++) {
      signerHashes.add(witnesses!.get(i).vkey().hash().to_hex());
    }
    expect(signerHashes.has(mergeKeyHash)).toBe(true);
    expect(signerHashes.has(operatorKeyHash)).toBe(true);
    await expect(signed.submit()).resolves.toMatch(/^[0-9a-f]{64}$/);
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
