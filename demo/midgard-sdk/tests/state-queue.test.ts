import "./state-queue.state-queue-abi.js";
import "./state-queue.state-queue-emulator-builders.js";

import { h32 } from "@al-ft/midgard-test-support/hex";
import type { UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  castConfirmedStateToData,
  EMPTY_HEADER_TRANSITION_COMMITMENTS,
  EMPTY_MERKLE_TREE_ROOT,
  type LinkedListNodeView,
  makeGenesisConfirmedState,
  requireOperatorWalletInputs,
  updateLatestBlocksDatumAndGetTheNewHeaderProgram,
} from "../src/index.js";

describe("state-queue operator funding inputs", () => {
  const tokenBearing: UTxO = {
    txHash: h32(0xaa),
    outputIndex: 0,
    address: "addr_test1vr0dummy",
    assets: { lovelace: 10_000_000n, [`${"bb".repeat(28)}01`]: 1n },
  };
  const pureAda: UTxO = {
    ...tokenBearing,
    txHash: h32(0xcc),
    assets: { lovelace: 5_000_000n },
  };
  const fund = (inputs: UTxO[]) =>
    Effect.runPromise(
      requireOperatorWalletInputs(inputs, "state_queue commit tx"),
    );

  it("retains all preset inputs, including tokens, datums and reference scripts", async () => {
    const inputs: UTxO[] = [
      tokenBearing,
      pureAda,
      { ...pureAda, txHash: h32(0x12), datum: "d87980" },
      {
        ...pureAda,
        txHash: h32(0x13),
        scriptRef: { type: "Native", script: "8200" },
      },
    ];
    await expect(fund(inputs)).resolves.toEqual(inputs);
    await expect(fund([tokenBearing])).resolves.toEqual([tokenBearing]);
  });

  it("rejects an empty wallet view", async () => {
    await expect(fund([])).rejects.toThrow(/operator wallet inputs/);
  });
});

describe("state-queue header validation boundary", () => {
  it("validates every source root/count pair before building a header", async () => {
    const lucid = {
      wallet: () => ({
        address: async () =>
          "addr_test1wzylc3gg4h37gt69yx057gkn4egefs5t9rsycmryecpsenswtdp58",
      }),
    } as unknown as Parameters<
      typeof updateLatestBlocksDatumAndGetTheNewHeaderProgram
    >[0];
    const latestBlocksDatum: LinkedListNodeView = {
      key: "Empty",
      next: "Empty",
      data: castConfirmedStateToData(
        makeGenesisConfirmedState(10n),
      ) as LinkedListNodeView["data"],
    };
    const sourceRoots = {
      withdrawalsRoot: h32(0x11),
      transactionsRoot: h32(0x22),
      depositsRoot: h32(0x33),
    };
    const commitments = {
      ...EMPTY_HEADER_TRANSITION_COMMITMENTS,
      transitionTraceRoot: h32(0x44),
      eventToStepRoot: h32(0x55),
      validationTracesRoot: EMPTY_MERKLE_TREE_ROOT,
      withdrawalCount: 1n,
      l2TransactionCount: 1n,
      depositCount: 1n,
      totalEventCount: 3n,
      transitionStepCount: 3n,
      validationTraceCount: 0n,
    };
    const updateProgram = (roots: typeof sourceRoots = sourceRoots) =>
      updateLatestBlocksDatumAndGetTheNewHeaderProgram(
        lucid,
        latestBlocksDatum,
        h32(0x77),
        roots.transactionsRoot,
        roots.depositsRoot,
        roots.withdrawalsRoot,
        commitments,
        11n,
        {
          blockSlot: 0n,
          expectedNetworkId: 0n,
          minFeeA: 0n,
          minFeeB: 0n,
          totalFees: 0n,
        },
      );
    const update = (roots: typeof sourceRoots = sourceRoots) =>
      Effect.runPromise(updateProgram(roots));

    await expect(update()).resolves.toMatchObject({
      header: {
        withdrawalsRoot: sourceRoots.withdrawalsRoot,
        transactionsRoot: sourceRoots.transactionsRoot,
        depositsRoot: sourceRoots.depositsRoot,
      },
    });

    for (const [label, rootField] of [
      ["withdrawals", "withdrawalsRoot"],
      ["transactions", "transactionsRoot"],
      ["deposits", "depositsRoot"],
    ] as const) {
      const invalid = await Effect.runPromise(
        Effect.either(
          updateProgram({
            ...sourceRoots,
            [rootField]: EMPTY_MERKLE_TREE_ROOT,
          }),
        ),
      );
      expect(invalid._tag).toBe("Left");
      if (invalid._tag === "Left") {
        expect(String(invalid.left.cause)).toContain(`${label}_root`);
      }
    }
  });
});
