import type { L1NodeTransport } from "@al-ft/l1-node-transport";
import { afterEach, describe, expect, it } from "vitest";

import {
  applyChainSyncEvent,
  decodeLedgerUtxos,
  type FactStore,
  openSqliteFactStore,
} from "../../src/index.js";
import {
  createPendingRead,
  L1FollowerNotAtNodeTipError,
  L1FollowerProvider,
  withFollowerAtNodeTipRetries,
} from "../../src/provider/index.js";
import {
  encodeSimTx,
  encodeUtxoAnswer,
  SIM_ORIGIN,
  SimChain,
  simStoreOptions,
  type SimTx,
  simTxHash,
  simUniverse,
  type SimUtxo,
} from "../../src/testing/index.js";

const U = simUniverse();
const T = U.trackedAddress;
const SEED: SimUtxo = {
  outRef: { txHash: Buffer.alloc(32, 0xaa), index: 0 },
  output: { address: T, lovelace: 10_000_000n },
};
const hex = (bytes: Buffer): string => bytes.toString("hex");
type Tip = Readonly<{ slot: number; hash: string }>;
const tipOf = (point: Readonly<{ slot: number; hash: Buffer }>): Tip => ({
  slot: point.slot,
  hash: hex(point.hash),
});

const step = (
  input: SimTx["inputs"][number],
  lovelace: bigint,
  nonce: number,
): SimTx => ({
  inputs: [input],
  outputs: [{ address: T, lovelace }],
  nonce,
});

const stores: FactStore[] = [];
afterEach(async () => {
  while (stores.length > 0) await stores.pop()!.close();
});

const harness = async () => {
  const store = openSqliteFactStore({
    ...simStoreOptions([], 3, "sqlite"),
    path: ":memory:",
  });
  stores.push(store);
  expect((await store.start()).kind).toBe("ready");
  expect((await store.initialize(SIM_ORIGIN)).kind).toBe("initialized");
  const seeded = await store.insertSeedOutputs(
    SIM_ORIGIN.point,
    decodeLedgerUtxos(encodeUtxoAnswer([SEED])).map(({ outRef, output }) => ({
      outRef,
      output,
    })),
  );
  expect(seeded?.kind).toBe("seeded");
  const chain = new SimChain(U, SIM_ORIGIN, store.trackedSet(), [SEED]);
  return {
    store,
    chain,
    seedOutRef: SEED.outRef,
  };
};

describe("createPendingRead", () => {
  it("retries when follower lags node tip and returns consistent facts once caught up", async () => {
    const h = await harness();
    const tx = step(h.seedOutRef, 4_000_000n, h.chain.nonce());
    const { event } = h.chain.forward([tx]);
    const nodeTip = tipOf(h.chain.tip.point);
    let attempts = 0;
    const read = createPendingRead({
      store: h.store,
      node: {
        mempoolTxs: async () => {
          attempts += 1;
          if (attempts === 2) {
            expect(
              (await applyChainSyncEvent(h.store, event)).result.kind,
            ).toBe("applied");
          }
          return [];
        },
      },
      nodeTip: async () => nodeTip,
    });

    const at = await withFollowerAtNodeTipRetries(() => read.atTip());
    expect(attempts).toBe(2);
    expect(at.view.point.slot).toBe(nodeTip.slot);
    expect(at.pending).toEqual([]);
    expect(await h.store.txByHash(simTxHash(tx))).not.toBeNull();
  });

  it("throws L1FollowerNotAtNodeTipError when follower remains behind tip", async () => {
    const h = await harness();
    h.chain.forward([]);
    const nodeTip = tipOf(h.chain.tip.point);
    const read = createPendingRead({
      store: h.store,
      node: { mempoolTxs: async () => [] },
      nodeTip: async () => nodeTip,
      retries: 1,
    });

    await expect(read.latest()).rejects.toBeInstanceOf(
      L1FollowerNotAtNodeTipError,
    );
  });

  it("overlays chained mempool transactions and refreshes memo on atTip()", async () => {
    const h = await harness();
    const step1 = step(h.seedOutRef, 4_000_000n, h.chain.nonce());
    const step2 = step(
      { txHash: simTxHash(step1), index: 0 },
      3_000_000n,
      h.chain.nonce(),
    );
    const mempool: SimTx[] = [step1];
    const read = createPendingRead({
      store: h.store,
      node: { mempoolTxs: async () => mempool.map(encodeSimTx) },
      nodeTip: async () => tipOf(h.chain.tip.point),
    });
    const provider = new L1FollowerProvider({
      store: h.store,
      transport: {
        withLedgerState: async (
          _at: unknown,
          use: (session: { query: () => Promise<Uint8Array> }) => unknown,
        ) => await use({ query: async () => encodeUtxoAnswer([]) }),
      } as unknown as L1NodeTransport,
      pending: read.latest,
    });
    const refOf = (tx: SimTx) => ({
      txHash: hex(simTxHash(tx)),
      outputIndex: 0,
    });
    const live = async () =>
      (
        await provider.getUtxosByOutRef([
          { txHash: hex(h.seedOutRef.txHash), outputIndex: 0 },
          refOf(step1),
          refOf(step2),
        ])
      ).map((u) => `${u.txHash}#${u.outputIndex.toString()}`);

    expect((await read.atTip()).pending.map((p) => p.txHash)).toEqual([
      hex(simTxHash(step1)),
    ]);
    expect(await live()).toEqual([`${hex(simTxHash(step1))}#0`]);

    // Submitting step2 at the same tip is visible after atTip() refreshes memo.
    mempool.push(step2);
    expect((await read.atTip()).pending.map((p) => p.txHash)).toEqual([
      hex(simTxHash(step1)),
      hex(simTxHash(step2)),
    ]);
    expect(await live()).toEqual([`${hex(simTxHash(step2))}#0`]);
  });
});
