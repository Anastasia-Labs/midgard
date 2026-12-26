import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { readActiveOperatorSchedule } from "../src/active-operator.js";

const OPERATOR_VKEY = "11".repeat(28);

describe("readActiveOperatorSchedule", () => {
  it("decodes NoActiveOperators and ActiveOperator from the live scheduler UTxO", async () => {
    const policy = "aa".repeat(28);
    const makeStore = (datum: Buffer | null) => ({
      cursor: async () => ({
        point: { slot: 1234, hash: Buffer.alloc(32) },
        height: 50,
        generation: 1,
        origin: { slot: 0, hash: Buffer.alloc(32) },
        prunedThroughSlot: 0,
      }),
      liveUtxos: async () =>
        ({
          kind: "ok",
          utxos: [
            {
              outRef: { txHash: Buffer.alloc(32), index: 0 },
              output: {
                address: Buffer.alloc(29),
                paymentCredential: null,
                stakeCredential: null,
                lovelace: 2_000_000n,
                assets: new Map(),
                datumHash: null,
                datum,
                scriptRef: null,
              },
              created: { slot: 1200, txIndex: 0 },
              seedSlot: null,
              spent: null,
            },
          ],
        }) as const,
    });

    expect(
      await readActiveOperatorSchedule(
        makeStore(
          Buffer.from(Data.to("NoActiveOperators", SDK.SchedulerDatum), "hex"),
        ),
        policy,
      ),
    ).toEqual({ operatorKeyHash: null, shiftStartTimeMs: null, slot: 1234 });

    expect(
      await readActiveOperatorSchedule(
        makeStore(
          Buffer.from(
            Data.to(
              {
                ActiveOperator: {
                  operator: OPERATOR_VKEY,
                  start_time: 1_700_000_000_000n,
                },
              },
              SDK.SchedulerDatum,
            ),
            "hex",
          ),
        ),
        policy,
      ),
    ).toEqual({
      operatorKeyHash: OPERATOR_VKEY,
      shiftStartTimeMs: 1_700_000_000_000n,
      slot: 1234,
    });
  });
});
