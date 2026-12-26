import type { FraudProofRawL1Snapshot } from "@al-ft/midgard-fault-proofs/workflow/raw-l1-snapshot";
import { decodeBlock, type OutRef } from "@al-ft/midgard-l1-follower";
import { SIM_ORIGIN } from "@al-ft/midgard-l1-follower/testing";
import { expect, it } from "vitest";

import {
  D,
  harness,
  K,
  T,
  X,
} from "../support/l1-follower-raw-reads-fixture.js";
import {
  RELEASE,
  requestFor,
  sourceOver,
} from "../support/l1-follower-raw-source-fixture.js";
import {
  commitTx,
  initTx,
  queueState,
} from "../support/l1-follower-state-queue-traffic.js";
import { dropRecord } from "../support/l1-follower-store-reset.js";

const label = ({ txHash, index }: OutRef): string =>
  `${txHash.toString("hex")}#${index.toString()}`;
const labels = (utxos: readonly Readonly<{ outRef: string }>[]): string[] =>
  utxos.map(({ outRef }) => outRef).sort();

/**
 * A watcher started long after a header was committed reads the commit as
 * history: the node no longer serves the ledger the commit spent from, and
 * the commit is paid for from an operator's wallet no one here follows.
 */
it("captures a header's history from the chain alone, once the txs that made its inputs are pruned, and again after a store reset", async () => {
  const h = await harness();
  const pay = async (address: Buffer): Promise<OutRef> => {
    const landed = await h.forward([
      {
        inputs: [h.chain.outsideInput()],
        outputs: [{ address, lovelace: 4_000_000n }],
        nonce: h.chain.nonce(),
      },
    ]);
    return { txHash: Buffer.from(landed.hashes[0]!, "hex"), index: 0 };
  };
  const unfollowed = await pay(X);
  const spent = await pay(T);
  const read = await pay(T);
  await h.forward([initTx(D)]);
  const before = queueState(h.chain, D)!;
  const commit = commitTx(before, D, unfollowed);
  const landed = await h.forward([
    {
      ...commit,
      inputs: [...commit.inputs, spent],
      referenceInputs: [...commit.referenceInputs!, read],
    },
  ]);
  await h.forward([
    {
      inputs: [read],
      outputs: [{ address: X, lovelace: 4_000_000n }],
      nonce: h.chain.nonce(),
    },
  ]);
  const [unit] = [...commit.mint!.get(D.stateQueueMint)!.keys()];
  for (let i = 0; i < K + 4; i += 1) await h.forward([]);

  const captured = async () => {
    await h.pruneAll();
    for (const { txHash } of [spent, read])
      expect(await h.store.txByHash(txHash)).toBeNull();
    const { snapshot } = await sourceOver(h, h.reads())
      .snapshotAuthority({
        releaseFinality: RELEASE,
        observationDepth: "release_finality",
      })
      .capture(requestFor(unit!.slice(-56)));
    const { history, transactions } = snapshot as FraudProofRawL1Snapshot;
    expect(history[0]!.transactionHashes).toEqual(landed.hashes);
    // The unfollowed coin is left out: it is no output of the deployment's.
    expect(labels(transactions[0]!.resolvedInputs)).toEqual(
      [before.tail.outRef, spent].map(label).sort(),
    );
    expect(labels(transactions[0]!.resolvedReferenceInputs)).toEqual(
      [before.lock.outRef, read].map(label).sort(),
    );
  };
  await captured();

  await dropRecord(h.store);
  expect(await h.store.start()).toMatchObject({ replaying: true });
  expect((await h.store.initialize(SIM_ORIGIN)).kind).toBe("initialized");
  for (const raw of h.chain.rawBlocks())
    expect((await h.store.applyBlock(decodeBlock(raw))).kind).toBe("applied");
  expect(await h.store.endTrackedSetReplay()).toBe("ended");
  await captured();
});
