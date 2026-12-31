import { describe, expect, it } from "vitest";

import {
  DaBondPoolJourneyResumeMismatchError,
  requireResumableQueue,
} from "./da-bond-pool-live-port.commit-within-ledger-validity.js";
import {
  ADA,
  challenger,
  tx,
} from "./da-bond-pool-live-port.da-bond-pool-live-port-endpoints-and-preconditions.test-support.js";
import { summarizeDaBondPoolTimeout } from "./da-bond-pool-live-port.summarize-da-bond-pool-timeout.js";

describe("DA bond pool live port: resuming after step 5", () => {
  const b2 = "b2".repeat(28);
  it("accepts a queue that holds only the recorded B2 behind its root", () => {
    expect(() => requireResumableQueue([b2], b2)).not.toThrow();
  });

  it("refuses an empty queue, another block, and a block after B2", () => {
    for (const headers of [[], ["b1".repeat(28)], [b2, "b3".repeat(28)]]) {
      expect(() => requireResumableQueue(headers, b2)).toThrow(
        DaBondPoolJourneyResumeMismatchError,
      );
      expect(() => requireResumableQueue(headers, b2)).toThrow(
        `holds [${headers.join(", ")}], not only the recorded B2 ${b2}`,
      );
    }
  });
});

describe("DA bond pool live port: Timeout evidence", () => {
  const poolAddress = "addr_test1_pool";
  const poolUnit = `${"cd".repeat(28)}`;
  const pool = {
    outRef: `${tx(9)}#1`,
    address: poolAddress,
    unit: poolUnit,
    lovelace: 700n * ADA,
    datum: "d87980",
  };
  const base = {
    txId: tx(10),
    fee: 100n * ADA,
    inputs: [`${tx(8)}#0`, pool.outRef],
    pool,
    challengerAddress: challenger,
  };

  it("reads the slash from the landed body", () => {
    expect(
      summarizeDaBondPoolTimeout({
        ...base,
        outputs: [
          {
            address: poolAddress,
            assets: { lovelace: 200n * ADA, [poolUnit]: 1n },
            datum: "d87980",
          },
          { address: challenger, assets: { lovelace: 12_427n * ADA } },
          { address: "addr_test1_actor_base", assets: { lovelace: 2n * ADA } },
        ],
        challengerRemainingLovelace: 12_000n * ADA,
      }),
    ).toEqual({
      txId: base.txId,
      fee: 100n * ADA,
      challengerOutputLovelace: 12_427n * ADA,
      challengerOutputCount: 1,
      poolBefore: 700n * ADA,
      poolAfter: 200n * ADA,
      poolDatumAndNftKept: true,
      challengerRemainingLovelace: 12_000n * ADA,
    });
  });

  it("flags a pool output that changed its datum or gained a token", () => {
    const summary = summarizeDaBondPoolTimeout({
      ...base,
      outputs: [
        {
          address: poolAddress,
          assets: {
            lovelace: 200n * ADA,
            [poolUnit]: 1n,
            ["ef".repeat(28)]: 1n,
          },
          datum: "d87980",
        },
        { address: challenger, assets: { lovelace: 1n } },
        { address: challenger, assets: { lovelace: 2n } },
      ],
    });
    expect(summary.poolDatumAndNftKept).toBe(false);
    expect(summary.challengerOutputCount).toBe(2);
    expect(summary.challengerOutputLovelace).toBe(3n);
    expect(summary).not.toHaveProperty("challengerRemainingLovelace");
    expect(
      summarizeDaBondPoolTimeout({
        ...base,
        outputs: [
          {
            address: poolAddress,
            assets: { lovelace: 200n * ADA, [poolUnit]: 1n },
            datum: "d87a80",
          },
        ],
      }).poolDatumAndNftKept,
    ).toBe(false);
  });

  it("refuses a Timeout that does not spend the pool or continues it twice", () => {
    const poolOutput = {
      address: poolAddress,
      assets: { lovelace: 200n * ADA, [poolUnit]: 1n },
      datum: "d87980",
    };
    expect(() =>
      summarizeDaBondPoolTimeout({
        ...base,
        inputs: [`${tx(8)}#0`],
        outputs: [poolOutput],
      }),
    ).toThrow("does not spend the observed pool");
    expect(() =>
      summarizeDaBondPoolTimeout({
        ...base,
        outputs: [poolOutput, poolOutput],
      }),
    ).toThrow("has 2 pool outputs");
  });
});
