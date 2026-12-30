import { describe, expect, it } from "vitest";

import {
  MIDGARD_CEK_ADVERSARIAL_HALF_CAP_SIZES as HALF_CAP_SIZES,
  MIDGARD_CEK_ADVERSARIAL_SHAPES,
  prepareMidgardCekShape,
} from "./cek-adversarial-shapes.js";
import {
  MIDGARD_CEK_TX_BUDGET,
  runMidgardCekProgram,
} from "./cek-uplc-terms.js";
import { measureWork } from "./work-count.js";

/**
 * Verdict-mode scaling gate shared across shard files so all 13 adversarial
 * shapes run concurrently across Vitest workers instead of sequentially in one
 * fork. Each shape is run at `n` and `2n` (near the per-transaction budget
 * cap); the `2n` run may do at most 5% more hashed bytes or semantic-store
 * reads per step than the `n` run.
 */
const MAX_WORK_PER_STEP_GROWTH = 1.05;

type Measured = {
  readonly hashedBytes: number;
  readonly storeReads: number;
  readonly stepCount: number;
  readonly halted: boolean;
  readonly budgetShare: number;
};

const measureVerdict = async (label: string, n: number): Promise<Measured> => {
  const shape = MIDGARD_CEK_ADVERSARIAL_SHAPES.find(
    (entry) => entry.label === label,
  );
  if (shape === undefined) throw new Error(`unknown shape ${label}`);
  const prepared = prepareMidgardCekShape(shape, n);
  const {
    result: run,
    hashedBytes,
    storeReads,
  } = await measureWork(() => runMidgardCekProgram(prepared, "verdict"));
  const memory = Number(run.terminalState.memory);
  const cpu = Number(run.terminalState.cpu);
  return {
    hashedBytes,
    storeReads,
    stepCount: run.stepCount,
    halted:
      run.stopReason === "halted" && run.terminalState.mode === "haltSuccess",
    budgetShare: Math.max(
      memory / Number(MIDGARD_CEK_TX_BUDGET.memory),
      cpu / Number(MIDGARD_CEK_TX_BUDGET.cpu),
    ),
  };
};

export const registerAdversarialShapesShard = (
  shardIndex: number,
  shardCount: number,
): void => {
  const entries = Object.entries(HALF_CAP_SIZES).filter(
    (_, index) => index % shardCount === shardIndex,
  );
  describe("structural executor verdict-mode scaling", () => {
    if (shardIndex === 0) {
      it("gates every adversarial shape but the deep environment", () => {
        expect(
          MIDGARD_CEK_ADVERSARIAL_SHAPES.map((shape) => shape.label).filter(
            (label) => HALF_CAP_SIZES[label] === undefined,
          ),
        ).toEqual(["deep environment"]);
      });
    }

    for (const [label, n] of entries) {
      // Two runs, the larger one near the budget cap: a few seconds on a
      // developer machine and several times that on a loaded CI runner.
      it(
        `${label} scales linearly up to the budget cap`,
        { timeout: 180_000 },
        async () => {
          const half = await measureVerdict(label, n);
          const full = await measureVerdict(label, 2 * n);
          expect(half.halted).toBe(true);
          expect(full.halted).toBe(true);
          expect(full.budgetShare).toBeGreaterThanOrEqual(0.9);
          expect(full.budgetShare).toBeLessThanOrEqual(1);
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
