/**
 * One list out of two: what the network says about an account, and what this
 * device asked for. A move must show once, and must show on every device.
 */
import { describe, expect, it } from "vitest";

import {
  type Activity,
  activityId,
  type Listed,
  mergeActivity,
} from "../src/web/activity.js";

const ME = "addr_test1me";
const send = (txHash: string, at: number, to = "addr_test1friend") =>
  ({ kind: "send", txHash, at, to, fee: "1", lovelace: "5" }) as const;
const withdrawal = (coin: string, at: number) =>
  ({
    kind: "withdrawal",
    eventId: `event of ${coin}`,
    l1TxHash: "cc",
    inclusionTime: at,
    at,
    coin,
    lovelace: "5",
  }) as const;
const prepared = {
  kind: "prepared-withdrawal",
  txHash: "aside",
  coin: "aside#0",
  at: 5,
  lovelace: "5",
} as const;

const listed = (item: Activity): Listed => ({
  item,
  observation: {
    kind: "transaction",
    status: { status: "committed", headLevel: "landed" },
  },
});
const merged = (
  asked: readonly Activity[],
  network: readonly Activity[],
): readonly string[] =>
  mergeActivity(ME, asked, network.map(listed)).map(
    ({ item }) => `${item.kind} ${activityId(item)} at ${item.at.toString()}`,
  );

describe("mergeActivity", () => {
  it("shows a payment once, at the time it was sent, however it is known", () => {
    expect(merged([send("aa", 3)], [])).toEqual(["send aa at 3"]);
    expect(merged([send("aa", 3)], [send("bb", 4), send("aa", 9)])).toEqual([
      "send bb at 4",
      "send aa at 3",
    ]);
  });

  it("tells an amount set aside and its withdrawal as one move", () => {
    const aside = send("aside", 6, ME);
    expect(merged([prepared], [aside])).toEqual([
      "prepared-withdrawal aside at 5",
    ]);
    // Asked for here, and then on a device that never saw either step.
    const asked = withdrawal("aside#0", 8);
    const move = ["withdrawal event of aside#0 at 8"];
    expect(merged([asked], [aside])).toEqual(move);
    expect(merged([], [asked, aside])).toEqual(move);
    // The page was closed while the withdrawal was being sent.
    expect(merged([prepared], [asked, aside])).toEqual(move);
    expect(merged([asked, prepared], [aside])).toEqual(move);
    expect(
      merged([{ ...asked, failed: "Never reached Cardano" }, prepared], []),
    ).toContain("prepared-withdrawal aside at 5");
  });

  it("keeps a payment whose change was later withdrawn", () => {
    expect(merged([], [withdrawal("aa#1", 8), send("aa", 3)])).toEqual([
      "withdrawal event of aa#1 at 8",
      "send aa at 3",
    ]);
  });
});
