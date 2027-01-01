import { JOURNEY_HEADER_END_AHEAD_MS } from "./fixture.js";

/**
 * The end time of a header the drill is about to build on a predecessor.
 *
 * A header starts where its predecessor ends and must end after that. A block
 * that absorbs a user event ends at the event's inclusion time, and the node
 * commits it minutes before that time arrives. A header built on it at once
 * would end before it starts, and the state queue would reject its commit, so
 * the predecessor's end time is waited out first.
 */
export const journeyHeaderEndTime = async (
  chain: {
    readonly now: () => number;
    readonly delaySlots: (slots: number) => unknown;
  },
  predecessorEndTime: bigint,
  onWait: () => void = () => undefined,
): Promise<bigint> => {
  for (let waited = false; ; waited = true) {
    const endTime = BigInt(chain.now() + JOURNEY_HEADER_END_AHEAD_MS);
    if (endTime > predecessorEndTime) return endTime;
    if (!waited) onWait();
    await chain.delaySlots(1);
  }
};
