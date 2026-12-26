import { Data, type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";
import { Effect, Either } from "effect";
import { describe, expect, it, vi } from "vitest";

import * as SDK from "../src/index.js";

const ADDRESS = "addr_test1statequeue";
const POLICY = "71".repeat(28);
const ROOT_UNIT = POLICY + SDK.STATE_QUEUE_ROOT_ASSET_NAME;
const hex32 = (n: number): string => n.toString(16).padStart(64, "0");

const sampleHeader = (nonce: number): SDK.Header => ({
  prevUtxosRoot: hex32(nonce),
  utxosRoot: hex32(nonce + 1),
  withdrawalsRoot: hex32(0),
  forcedTransactionsRoot: hex32(0),
  transactionsRoot: hex32(0),
  depositsRoot: hex32(0),
  transitionTraceRoot: hex32(0),
  eventToStepRoot: hex32(0),
  validationTracesRoot: hex32(0),
  withdrawalCount: 0n,
  forcedTransactionCount: 0n,
  l2TransactionCount: 0n,
  depositCount: 0n,
  totalEventCount: 0n,
  transitionStepCount: 0n,
  validationTraceCount: 0n,
  startTime: 1_000n,
  endTime: 2_000n,
  blockSlot: BigInt(nonce),
  expectedNetworkId: 0n,
  minFeeA: 1n,
  minFeeB: 2_000n,
  totalFees: 0n,
  prevHeaderHash: "00".repeat(28),
  operatorVkey: "ab".repeat(28),
  protocolVersion: 1n,
});

const rootUtxo = (txHash: string, link: string | null): UTxO => ({
  txHash,
  outputIndex: 0,
  address: ADDRESS,
  assets: { lovelace: 2_000_000n, [ROOT_UNIT]: 1n },
  datum: Data.to(
    {
      data: {
        Root: {
          data: Data.castTo(
            {
              headerHash: "00".repeat(28),
              prevHeaderHash: "00".repeat(28),
              utxoRoot: hex32(0),
              startTime: 0n,
              endTime: 1_000n,
              protocolVersion: 1n,
              eventBlocksCount: 0n,
              mmrRoot: SDK.MMR_EMPTY_ROOT,
            },
            SDK.ConfirmedState,
          ),
        },
      },
      link,
    },
    SDK.LinkedListDatum,
  ),
  datumHash: null,
  scriptRef: null,
});

const nodeUtxo = (txHash: string, header: SDK.Header, link: string | null) => {
  const headerHash = SDK.stateQueueHeaderHash(header);
  const unit = POLICY + SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + headerHash;
  return {
    headerHash,
    unit,
    utxo: {
      txHash,
      outputIndex: 0,
      address: ADDRESS,
      assets: { lovelace: 2_000_000n, [unit]: 1n },
      datum: Data.to(
        {
          data: {
            Node: {
              data: Data.castTo(
                {
                  header,
                  block_time: 2_000n,
                  da_commitment: hex32(9),
                  availability_challenge: null,
                  proven_fraud: null,
                },
                SDK.StateQueueNode,
              ),
            },
          },
          link,
        },
        SDK.LinkedListDatum,
      ),
      datumHash: null,
      scriptRef: null,
    } satisfies UTxO,
  };
};

describe("fetchConfirmedStateAndItsLinkProgram (O(1) 2-call lookup)", () => {
  const config: SDK.StateQueueFetchConfig = {
    stateQueueAddress: ADDRESS,
    stateQueuePolicyId: POLICY,
  };

  it("fetches root then head with two utxosAtWithUnit calls and never scans utxosAt", async () => {
    const head = nodeUtxo("22".repeat(32), sampleHeader(1), null);
    const root = rootUtxo("11".repeat(32), head.headerHash);
    const utxosAt = vi.fn(() => {
      throw new Error("unexpected full address scan");
    });
    const utxosAtWithUnit = vi.fn(async (_address: string, unit: string) => {
      if (unit === ROOT_UNIT) return [root];
      if (unit === head.unit) return [head.utxo];
      return [];
    });
    const lucid = { utxosAt, utxosAtWithUnit } as unknown as LucidEvolution;

    const result = await Effect.runPromise(
      SDK.fetchConfirmedStateAndItsLinkProgram(lucid, config),
    );

    expect(utxosAt).not.toHaveBeenCalled();
    expect(utxosAtWithUnit).toHaveBeenCalledTimes(2);
    expect(utxosAtWithUnit).toHaveBeenNthCalledWith(1, ADDRESS, ROOT_UNIT);
    expect(utxosAtWithUnit).toHaveBeenNthCalledWith(2, ADDRESS, head.unit);
    expect(result.confirmed.utxo.txHash).toBe(root.txHash);
    expect(result.link.utxo.txHash).toBe(head.utxo.txHash);
  });

  it("fails with LinkedListError after 1 lookup when the root has no queued link", async () => {
    const root = rootUtxo("11".repeat(32), null);
    const utxosAtWithUnit = vi.fn(async () => [root]);
    const lucid = { utxosAtWithUnit } as unknown as LucidEvolution;

    const outcome = await Effect.runPromise(
      Effect.either(SDK.fetchConfirmedStateAndItsLinkProgram(lucid, config)),
    );

    expect(Either.isLeft(outcome)).toBe(true);
    expect(Either.isLeft(outcome) && outcome.left).toBeInstanceOf(
      SDK.LinkedListError,
    );
    expect(utxosAtWithUnit).toHaveBeenCalledTimes(1);
  });

  it("fails with StateQueueError when root count is not 1", async () => {
    const utxosAtWithUnit = vi.fn(async () => []);
    const lucid = { utxosAtWithUnit } as unknown as LucidEvolution;

    const outcome = await Effect.runPromise(
      Effect.either(SDK.fetchConfirmedStateAndItsLinkProgram(lucid, config)),
    );

    expect(Either.isLeft(outcome)).toBe(true);
    expect(Either.isLeft(outcome) && outcome.left).toBeInstanceOf(
      SDK.StateQueueError,
    );
  });
});
