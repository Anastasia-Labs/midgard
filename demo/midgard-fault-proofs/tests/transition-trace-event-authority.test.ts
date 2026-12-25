import { TxOrderDatum } from "@al-ft/midgard-sdk/users";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  requireTransitionTraceEventAuthority,
  requireTransitionTraceL1Events,
  unsafeCreateTransitionTraceEventAuthorityFromRawForTest,
} from "../src/transition-trace/l1-events.js";
import { replayEventWindow } from "../src/transition-trace/replay-event-window.js";
import { FRAUD_PROOF_RAW_L1_SNAPSHOT_AUTHORITY } from "../src/workflow/raw-l1-snapshot.compute-fraud-proof-raw-l1-snapshot-evidence-digest.js";
import {
  computeFraudProofReleaseFinalityPolicyDigest,
  FRAUD_PROOF_RELEASE_FINALITY_POLICY_SCHEMA_VERSION,
  RELEASE_L1_FINALITY_POLICY,
} from "../src/workflow/release-finality-policy.js";
import {
  buildCanonicalBlockFixture,
  buildFixtureTransaction,
  outRefCbor,
} from "./helpers/canonical-block-evidence-fixture.js";
import { TRANSITION_HISTORY_FIXTURE_PARAMETERS } from "./helpers/transition-history-fixture.js";
import { buildRetainedPlutusIdentityFixture } from "./support/retained-reason-classifier.build-retained-plutus-fixture.js";
import { captureRetainedPlutusIdentityOrigins } from "./support/retained-reason-classifier.capture-retained-plutus-identity-origins.js";
import {
  advance,
  capture,
  changeDatum,
  withLaterEvent,
} from "./support/transition-l1-snapshot.js";

describe("transition event authority raw test transport", () => {
  it("bounds empty event windows by inclusion time, including a newly due order", async () => {
    const retained = await buildRetainedPlutusIdentityFixture(
      { verdict: "accepted" },
      { sourceKind: "forced" },
    );
    const events = await captureRetainedPlutusIdentityOrigins(retained);
    const seed = requireTransitionTraceL1Events(events).snapshot;
    const startTime = retained.block.header.endTime;
    const header = {
      ...retained.block.header,
      forcedTransactionCount: 0n,
      startTime,
      endTime: startTime + 1n,
    };
    const original = replayEventWindow(events);
    const updated = replayEventWindow(
      await capture(withLaterEvent(advance(seed), header.endTime, "02", 1n)),
    );
    expect(original(header)).toBeDefined();
    expect(updated(header)).toBeUndefined();
    const continuation = { ...header, startTime: header.endTime };
    expect(updated(continuation)).toBe(original(header));
    expect(updated({ ...continuation, depositCount: 1n })).toBeUndefined();

    // A block with its own order is bound to that order's content.
    const own = retained.block.header;
    const ownWindow = original(own);
    expect(ownWindow).toBeDefined();
    expect(updated(own)).toBe(ownWindow);
    expect(ownWindow).not.toBe(original(header));
    expect(original({ ...own, forcedTransactionCount: 2n })).toBeUndefined();
    const order = seed.scopes.find(
      ({ role }) => role === "forced_transaction_event",
    )!.utxos[0]!;
    const datum = Data.from(order.datumCbor!, TxOrderDatum);
    const edited = changeDatum(
      seed,
      Number(order.outRef.split("#")[1]),
      Data.to(
        { ...datum, refund_datum: { InlineDatum: { data: 1n } } },
        TxOrderDatum,
      ),
    );
    const editedWindow = replayEventWindow(await capture(edited))(own);
    expect(editedWindow).toBeDefined();
    expect(editedWindow).not.toBe(ownWindow);
  });

  it("admits raw observations on every capture and rejects malformed hub output bytes", async () => {
    const transaction = buildFixtureTransaction({
      spendInputs: [outRefCbor(0x1d, 0n)],
      fee: 0n,
    });
    const fixture = {
      block: await buildCanonicalBlockFixture({ transactions: [transaction] }),
      transaction,
      orderKey: { transactionId: "52".repeat(32), outputIndex: 0n },
    };
    const seed = requireTransitionTraceL1Events(
      await captureRetainedPlutusIdentityOrigins(fixture, { omitEvent: true }),
    ).snapshot;
    // Must equal the retained fixture's policy, which follows the selected profile.
    const policy = { ...RELEASE_L1_FINALITY_POLICY };
    const binding = {
      hubOraclePolicyId: "d1".repeat(28),
      network: "Preprod",
      releaseFinality: {
        schemaVersion: FRAUD_PROOF_RELEASE_FINALITY_POLICY_SCHEMA_VERSION,
        hubOraclePolicyId: "d1".repeat(28),
        blueprintHash: "e1".repeat(32),
        policyDigest: computeFraudProofReleaseFinalityPolicyDigest(policy),
        policy,
      },
      resolvedContracts: {
        hubOraclePolicyId: "61".repeat(28),
        contracts: {
          transitionTrace: { history: TRANSITION_HISTORY_FIXTURE_PARAMETERS },
        },
      },
      definition: { headerHash: fixture.block.headerHash },
    } as Parameters<
      typeof unsafeCreateTransitionTraceEventAuthorityFromRawForTest
    >[0]["binding"];
    let malformed = false;
    let captures = 0;
    const authority = unsafeCreateTransitionTraceEventAuthorityFromRawForTest({
      binding,
      authority: {
        authorityVersion: FRAUD_PROOF_RAW_L1_SNAPSHOT_AUTHORITY,
        capture: async (request) => {
          captures++;
          return {
            snapshot: {
              ...seed,
              headerHash: request.headerHash,
              historyUnits: request.historyUnits,
              history: request.historyUnits.map((unit) => {
                const row = seed.history.find(
                  (history) => history.unit === unit,
                );
                if (row === undefined)
                  throw new Error("Requested history is unavailable");
                return row;
              }),
              scopes: request.scopes.map((scope) => ({
                ...scope,
                utxos: (
                  seed.scopes.find(
                    (existing) => existing.address === scope.address,
                  )?.utxos ?? []
                ).map((utxo) =>
                  malformed ? { ...utxo, outputCbor: "00" } : utxo,
                ),
              })),
            },
            pending: [],
          };
        },
      },
    });
    const capture = requireTransitionTraceEventAuthority(authority);
    const admitted = await capture(fixture.block.headerHash);
    expect(requireTransitionTraceL1Events(admitted).snapshot.headerHash).toBe(
      fixture.block.headerHash,
    );
    const successfulCaptures = captures;
    malformed = true;
    await expect(capture(fixture.block.headerHash)).rejects.toThrow();
    expect(captures).toBeGreaterThan(successfulCaptures);
    expect(() =>
      requireTransitionTraceEventAuthority({
        hubOraclePolicyId: binding.hubOraclePolicyId,
      }),
    ).toThrow("not admitted");
  });
});
