import { describe, expect, it } from "vitest";

import { JOURNEY_HEADER_END_AHEAD_MS } from "./fixture.js";
import { journeyHeaderEndTime } from "./staging.header-end-time.js";

const clock = (startMs: number, slotMs = 1_000) => {
  let nowMs = startMs;
  let slotsWaited = 0;
  return {
    now: () => nowMs,
    delaySlots: (slots: number) => {
      nowMs += slots * slotMs;
      slotsWaited += slots;
      return Promise.resolve();
    },
    slotsWaited: () => slotsWaited,
  };
};

describe("the end time of a header the drill builds", () => {
  it("is a fixed interval ahead of now when the predecessor has ended", async () => {
    const chain = clock(500_000);
    expect(await journeyHeaderEndTime(chain, 400_000n)).toBe(
      BigInt(500_000 + JOURNEY_HEADER_END_AHEAD_MS),
    );
    expect(chain.slotsWaited()).toBe(0);
  });

  it("is after the end time of a predecessor committed ahead of it", async () => {
    const chain = clock(500_000);
    const predecessorEndTime = BigInt(
      500_000 + JOURNEY_HEADER_END_AHEAD_MS + 240_000,
    );
    let announced = 0;
    const endTime = await journeyHeaderEndTime(
      chain,
      predecessorEndTime,
      () => (announced += 1),
    );
    expect(endTime).toBeGreaterThan(predecessorEndTime);
    expect(endTime).toBe(BigInt(chain.now() + JOURNEY_HEADER_END_AHEAD_MS));
    expect(chain.slotsWaited()).toBe(241);
    expect(announced).toBe(1);
  });

  it("does not equal its predecessor's end time, which would leave it empty", async () => {
    const chain = clock(500_000);
    const predecessorEndTime = BigInt(500_000 + JOURNEY_HEADER_END_AHEAD_MS);
    expect(
      await journeyHeaderEndTime(chain, predecessorEndTime),
    ).toBeGreaterThan(predecessorEndTime);
  });
});
