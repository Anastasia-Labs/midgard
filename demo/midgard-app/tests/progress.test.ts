/**
 * What a person is told about their money. Each case is a claim that would be
 * wrong to make early: that funds arrived, are final, were paid or never left.
 */
import { describe, expect, it } from "vitest";

import { type Activity, type Observation } from "../src/web/activity.js";
import { progressOf } from "../src/web/progress.js";

const MINUTE = 60_000;
const DAY = 24 * 60 * MINUTE;
const NOW = Date.UTC(2026, 11, 22);
const common = { at: NOW - 40 * MINUTE, lovelace: "5000000" };
const event = {
  eventId: "00",
  l1TxHash: "aa",
  inclusionTime: NOW - 10 * MINUTE,
  expiresAt: NOW - 35 * MINUTE,
};
const send: Activity = {
  ...common,
  kind: "send",
  txHash: "bb",
  to: "addr_test1",
  fee: "1",
};
const deposit: Activity = { ...common, ...event, kind: "deposit" };
const withdrawal: Activity = {
  ...common,
  ...event,
  kind: "withdrawal",
  coin: "bb#0",
};

const transaction = (
  status: "accepted" | "committed" | "rejected" | "not_found",
  headLevel?: "soft" | "landed" | "merged",
): Observation => ({
  kind: "transaction",
  status: { status, headLevel },
});
const deposited = (status: "awaiting" | "projected"): Observation => ({
  kind: "deposit",
  status: { status },
});
const withdrawn = (
  status: "awaiting" | "projected" | "settled" | "refunded",
  validity: string | null = null,
  blockTime: string | null = null,
): Observation => ({
  kind: "withdrawal",
  status: { status, validity, blockTime },
});

const at = (item: Activity, observation?: Observation, now = NOW) => {
  const { headline, outcome } = progressOf(item, observation, now, {
    blockMaturityMs: 7 * DAY,
    eventWaitMs: 30 * MINUTE,
  });
  return [headline, outcome ?? "going on"];
};

describe("progressOf", () => {
  it.each<[string, Observation | undefined, string, string]>([
    ["accepted", transaction("accepted", "soft"), "Accepted", "going on"],
    [
      "in a disputable block",
      transaction("committed", "landed"),
      "Written to Cardano",
      "going on",
    ],
    ["in a merged block", transaction("committed", "merged"), "Final", "done"],
    [
      "refused",
      transaction("rejected"),
      "Refused, your funds did not move",
      "failed",
    ],
    // The signed payment can still be taken, so it is never called lost.
    [
      "unknown to the node for long",
      transaction("not_found"),
      "Not confirmed yet",
      "going on",
    ],
    ["not asked about yet", undefined, "Sending", "going on"],
  ])("a send that is %s", (_, observation, ...said) => {
    expect(at(send, observation)).toEqual(said);
  });

  it("tells a deposit that arrived from one still waiting or lost", () => {
    expect(at(deposit, deposited("awaiting"))).toEqual([
      "Arrives with the next block",
      "going on",
    ]);
    expect(at(deposit, deposited("projected"))).toEqual(["Arrived", "done"]);
    expect(at(deposit)).toEqual(["On its way to Cardano", "going on"]);
    const missing: Observation = { kind: "deposit", status: undefined };
    expect(at(deposit, missing)[1]).toBe("failed");
    // Cardano can still take it, or the node has only just heard.
    const early = { ...deposit, expiresAt: NOW - MINUTE };
    expect(at(early, missing)[1]).toBe("going on");
  });

  it("calls a withdrawal paid only when Cardano paid it", () => {
    const valid = withdrawn("projected", "WithdrawalIsValid");
    expect(at(withdrawal, valid)).toEqual([
      "Paid out in about 7 days",
      "going on",
    ]);
    expect(at(withdrawal, valid, NOW + 8 * DAY)).toEqual([
      "Being paid out",
      "going on",
    ]);
    // Its block came two days late, and the wait starts with the block.
    const late = new Date(NOW + 2 * DAY).toISOString();
    expect(
      at(withdrawal, withdrawn("projected", "WithdrawalIsValid", late)),
    ).toEqual(["Paid out in about 9 days", "going on"]);
    expect(at(withdrawal, withdrawn("settled", "WithdrawalIsValid"))).toEqual([
      "Paid out",
      "done",
    ]);
    expect(at(withdrawal, withdrawn("projected", "Unpayable"))[1]).toBe(
      "failed",
    );
    expect(at(withdrawal, withdrawn("refunded"))[1]).toBe("failed");
  });
});
