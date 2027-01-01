import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  commitValidationTraceV1,
  type ValidationMachineReplayInput,
} from "../../src/index.js";
import { shapeSpendInput } from "./adversarial-shape-spend-input.js";
import { MIDGARD_CEK_ADVERSARIAL_HALF_CAP_SIZES } from "./cek-adversarial-shapes.js";
import { measureWork } from "./work-count.js";

/**
 * Commit-mode scaling gate shared across shard files so all 13 adversarial
 * shapes run concurrently across Vitest workers instead of sequentially in one
 * fork. Each shape is run at `n` and `2n` (near the per-transaction budget
 * cap); the `2n` commit may do at most 5% more hashed bytes or semantic-store
 * reads per step than the `n` commit.
 */
const MAX_WORK_PER_STEP_GROWTH = 1.05;

type Measured = {
  readonly hashedBytes: number;
  readonly storeReads: number;
  readonly stepCount: number;
  readonly accepted: boolean;
};

const measureCommit = async (
  input: ValidationMachineReplayInput,
): Promise<Measured> => {
  const {
    result: commitment,
    hashedBytes,
    storeReads,
  } = await measureWork(() =>
    Effect.runPromise(commitValidationTraceV1(input)),
  );
  return {
    hashedBytes,
    storeReads,
    stepCount: commitment.descriptor.stepCount,
    accepted: commitment.descriptor.verdict === "accepted",
  };
};

export const registerCommitScalingShard = (
  shardIndex: number,
  shardCount: number,
): void => {
  const entries = Object.entries(MIDGARD_CEK_ADVERSARIAL_HALF_CAP_SIZES).filter(
    (_, index) => index % shardCount === shardIndex,
  );
  describe("validation trace commit-mode scaling", () => {
    for (const [label, n] of entries) {
      // Two commits, the larger one near the budget cap: about ten seconds on
      // a developer machine and several times that on a loaded CI runner.
      it(
        `${label} commits linearly up to the budget cap`,
        { timeout: 300_000 },
        async () => {
          const half = await measureCommit(await shapeSpendInput(label, n));
          const full = await measureCommit(await shapeSpendInput(label, 2 * n));
          expect(half.accepted).toBe(true);
          expect(full.accepted).toBe(true);
          expect(half.hashedBytes).toBeGreaterThan(0);
          expect(full.stepCount).toBeGreaterThan(half.stepCount);
          expect(full.hashedBytes / full.stepCount).toBeLessThanOrEqual(
            MAX_WORK_PER_STEP_GROWTH * (half.hashedBytes / half.stepCount),
          );
          expect(full.storeReads / full.stepCount).toBeLessThanOrEqual(
            MAX_WORK_PER_STEP_GROWTH * (half.storeReads / half.stepCount),
          );
        },
      );
    }
  });
};
