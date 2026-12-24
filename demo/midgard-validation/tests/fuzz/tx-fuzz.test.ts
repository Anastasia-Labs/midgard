import { randomInt } from "node:crypto";

import { afterAll, beforeAll, describe, expect, it } from "vitest";

import { runTxCase, type TxCaseResult } from "./tx-fuzz.legs.js";
import {
  makeReference,
  type Reference,
  referenceBinary,
} from "./tx-fuzz.reference.js";
import { txFuzzScenario } from "./tx-fuzz.scenario.js";

/**
 * The transaction differential: generated PlutusV3 spends over generated
 * ledger fields, each through the verdict leg, the full trace builder in both
 * directions, the cost check across modes and, when `MIDGARD_TX_FUZZ_UPLC_BIN`
 * names an evaluator, the reference leg (`tx-fuzz.legs.ts`).
 */

const FIXED_SEEDS = 64;
const fixedSeed = (index: number): number => 0xe3_0000 + index;

const CORPUS_SEEDS = [
  330_470_803, 590_911_258, 1_479_182_247, 1_405_241_274, 322_290_577,
  1_088_032_817, 345_237_037,
] as const;
const CHUNK = 16;

const releaseSeconds = Number(process.env.MIDGARD_TX_FUZZ_SECONDS ?? "0");

type TxRunSummary = {
  cases: number;
  referenced: number;
  readonly verdicts: Record<string, number>;
  readonly divergences: string[];
};

const emptySummary = (): TxRunSummary => ({
  cases: 0,
  referenced: 0,
  verdicts: {},
  divergences: [],
});

const bump = (counts: Record<string, number>, key: string): void => {
  counts[key] = (counts[key] ?? 0) + 1;
};

describe("transaction differential", () => {
  let reference: Reference | undefined;

  beforeAll(() => {
    const binary = referenceBinary();
    reference = binary === undefined ? undefined : makeReference(binary);
  });

  afterAll(() => {
    reference?.close();
  });

  const run = async (
    seeds: readonly number[],
    summary: TxRunSummary,
  ): Promise<void> => {
    for (let start = 0; start < seeds.length; start += CHUNK) {
      const results: TxCaseResult[] = [];
      for (const seed of seeds.slice(start, start + CHUNK)) {
        results.push(await runTxCase(await txFuzzScenario(seed), reference));
      }
      for (const result of results) {
        summary.cases += 1;
        if (result.referenced) summary.referenced += 1;
        bump(
          summary.verdicts,
          `${result.verdict}${result.rejectionCode === null ? "" : `/${result.rejectionCode}`}`,
        );
        summary.divergences.push(
          ...result.divergences.map((detail) => `${result.label}: ${detail}`),
        );
      }
    }
  };

  const log = (name: string, summary: TxRunSummary): void =>
    console.info(
      `tx fuzz ${name}: ${JSON.stringify({ ...summary, divergences: summary.divergences.length })}`,
    );

  const expectReference = (summary: TxRunSummary): void => {
    if (process.env.MIDGARD_TX_FUZZ_UPLC_BIN !== undefined) {
      expect(summary.referenced).toBeGreaterThan(0);
    }
  };

  it(
    "agrees on every leg of the fixed seed set",
    { timeout: 1_800_000 },
    async () => {
      const summary = emptySummary();
      await run(
        Array.from({ length: FIXED_SEEDS }, (_, index) => fixedSeed(index)),
        summary,
      );
      log("fixed seed set", summary);
      expect(summary.divergences).toStrictEqual([]);
      expectReference(summary);
      expect(Object.keys(summary.verdicts).length).toBeGreaterThan(1);
    },
  );

  it(
    "agrees on every leg of the corpus seeds",
    { timeout: 600_000 },
    async () => {
      const summary = emptySummary();
      await run(CORPUS_SEEDS, summary);
      log("corpus seeds", summary);
      expect(summary.divergences).toStrictEqual([]);
      expectReference(summary);
    },
  );

  it.runIf(releaseSeconds > 0)(
    "agrees over a time-boxed random run",
    { timeout: (releaseSeconds + 600) * 1000 },
    async () => {
      const deadline = Date.now() + releaseSeconds * 1000;
      const summary = emptySummary();
      while (Date.now() < deadline) {
        await run(
          Array.from({ length: CHUNK }, () => randomInt(2 ** 31)),
          summary,
        );
      }
      log("random run", summary);
      expect(summary.divergences).toStrictEqual([]);
    },
  );
});
