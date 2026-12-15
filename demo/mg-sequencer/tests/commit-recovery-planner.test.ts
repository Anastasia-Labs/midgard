import { describe, expect, it } from "vitest";

import { shouldSkipIdleCommitBehindUnmergedTail } from "../src/workers/utils/commit-block-planner.plan-scheduler-aware-commit-selection.js";

describe("commit recovery planner", () => {
  it("skips idle commit attempts behind an unmerged tail only when no work is pending", () => {
    expect(
      shouldSkipIdleCommitBehindUnmergedTail({
        stateQueueHasUnmergedTail: true,
        mempoolTxCount: 0,
        processedTxCount: 0,
        pendingUserEventCount: 0,
      }),
    ).toBe(true);

    expect(
      shouldSkipIdleCommitBehindUnmergedTail({
        stateQueueHasUnmergedTail: true,
        mempoolTxCount: 1,
        processedTxCount: 0,
        pendingUserEventCount: 0,
      }),
    ).toBe(false);

    expect(
      shouldSkipIdleCommitBehindUnmergedTail({
        stateQueueHasUnmergedTail: false,
        mempoolTxCount: 0,
        processedTxCount: 0,
        pendingUserEventCount: 0,
      }),
    ).toBe(false);
  });
});
