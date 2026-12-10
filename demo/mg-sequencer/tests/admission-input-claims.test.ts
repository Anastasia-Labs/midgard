/**
 * First-seen input claims, over real HTTP on a real database through the
 * production pending pool and tx-queue processor: a second `/submit` tx
 * spending an input a pending tx claimed is refused with 409 and the first
 * is untouched; the claims go when the first tx's verdict lands or the
 * processor forgets it; and the check answers while Phase B holds its lock.
 */

import { Emulator, generateSeedPhrase, Lucid } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { afterEach, beforeAll, describe, expect, it, vi } from "vitest";

import { markMempoolLedgerStale } from "../src/services/globals.with-l1-control-plane-held.js";
import { MempoolLedgerCache } from "../src/services/mempool-ledger-cache.mempool-ledger-cache-service.js";
import { PendingPool } from "../src/services/pending-pool.js";
import {
  buildTransfer,
  l2Output,
  operatorFromSeed,
  PEER_TEST_TXS_PROTOCOL,
  type PeerNode,
  signedPeerRequest,
  startShardNode,
  submitTx,
} from "./helpers/l2-peer-node.js";

const sender = operatorFromSeed(generateSeedPhrase());
const receiver = operatorFromSeed(generateSeedPhrase());
const user = operatorFromSeed(generateSeedPhrase());
const funding = l2Output(user, 0x31, 50_000_000n);

let lucid: Awaited<ReturnType<typeof Lucid>>;
const nodes: PeerNode[] = [];

const nodeOptions = () => ({
  operator: receiver,
  activeOperators: [sender.keyHash, receiver.keyHash],
  lucid,
});

/** A node on this file's emptied shard whose ledger holds `funding`. */
const startNode = async () => {
  const node = await startShardNode(nodeOptions());
  nodes.push(node);
  await node.seedLedger([funding]);
  return node;
};

beforeAll(async () => {
  lucid = await Lucid(new Emulator([]), "Custom");
});

afterEach(async () => {
  for (const node of nodes.splice(0)) await node.close();
});

type SpentReply = {
  readonly error: string;
  readonly reason: "claimed" | "not_in_ledger";
  readonly message: string;
  readonly txId: string;
  readonly outRef: string;
  readonly spentBy?: string;
};

const submit = async (node: PeerNode, txCbor: Uint8Array) => {
  const reply = await submitTx(node.url, txCbor);
  return {
    status: reply.status,
    body: JSON.parse(reply.body.toString()) as Record<string, unknown>,
  };
};

/** Submits `tx` and expects the spent-input refusal. */
const expectSpent = async (
  node: PeerNode,
  tx: { readonly txCbor: Uint8Array; readonly txIdHex: string },
  expected: Pick<SpentReply, "reason" | "spentBy">,
) => {
  const reply = await submit(node, tx.txCbor);
  expect(reply.status).toBe(409);
  const body = reply.body as SpentReply;
  expect(body).toMatchObject({
    error: "E_INPUT_SPENT",
    txId: tx.txIdHex,
    ...expected,
  });
  if (expected.spentBy === undefined) expect(body.spentBy).toBeUndefined();
  expect(body.message).toContain(`/tx-status for transaction ${tx.txIdHex}`);
  return body;
};

const statusOf = async (node: PeerNode, txId: Buffer) =>
  (await node.admissions()).find((row) => row.tx_id.equals(txId))?.status;

/** Loads the node's validation cache, as its first validation batch does. */
const warmCache = (node: PeerNode) =>
  node.run(
    Effect.flatMap(MempoolLedgerCache, (cache) =>
      cache.withPhaseBLock(cache.currentState),
    ),
  );

/** Every claim the node holds is gone (the index is empty). */
const expectNoClaims = async (node: PeerNode) =>
  expect((await node.run(PendingPool)).claimStats()).toEqual({
    txs: 0,
    claims: 0,
    produced: 0,
  });

/** Two transfers of `funding` by `user`: the second double-spends it. */
const doubleSpend = async (node: PeerNode) => ({
  first: await buildTransfer(user, [funding], 10_000_000n, node.config),
  second: await buildTransfer(user, [funding], 20_000_000n, node.config),
});

/**
 * A parent transfer of `funding` and two children that each spend the
 * parent's first output, built against a scratch node that accepted the
 * parent and then closed.
 */
const buildForkedChain = async () => {
  const scratch = await startShardNode(nodeOptions());
  try {
    await scratch.seedLedger([funding]);
    const parent = await buildTransfer(
      user,
      [funding],
      10_000_000n,
      scratch.config,
    );
    expect((await submitTx(scratch.url, parent.txCbor)).status).toBe(202);
    await scratch.drain();
    const outputs = (await scratch.spendable(user.address)).filter(
      (utxo) => utxo.txHash === parent.txIdHex && utxo.outputIndex === 0,
    );
    expect(outputs).toHaveLength(1);
    return {
      parent,
      child: await buildTransfer(user, outputs, 5_000_000n, scratch.config),
      sibling: await buildTransfer(user, outputs, 6_000_000n, scratch.config),
    };
  } finally {
    await scratch.close();
  }
};

describe("first-seen input claims", () => {
  it("refuses a double spend of a pending input with 409 and leaves the first tx alone", async () => {
    const node = await startNode();
    const { first, second } = await doubleSpend(node);

    expect((await submit(node, first.txCbor)).status).toBe(202);
    const refusal = await expectSpent(node, second, {
      reason: "claimed",
      spentBy: first.txIdHex,
    });
    expect(refusal.outRef).toBe(funding.outrefCbor.toString("hex"));
    // The duplicate lookup comes first: the first tx resubmitted is still
    // its own duplicate, not a spender of its own claims.
    expect(await submit(node, first.txCbor)).toMatchObject({
      status: 200,
      body: { duplicate: true },
    });

    await node.drain();
    expect(await statusOf(node, first.txId)).toBe("accepted");
    expect(await statusOf(node, second.txId)).toBeUndefined();
    // The verdict released the claim: the input is now simply spent.
    await expectSpent(node, second, { reason: "not_in_ledger" });
    await expectNoClaims(node);
  });

  it("releases a rejected tx's claims, so the next spender is admitted", async () => {
    const node = await startNode();
    const { second } = await doubleSpend(node);
    // A transfer of `funding` and an output the ledger never held. Ingress
    // admits it (the ledger view is still cold, so it cannot tell), and it
    // claims `funding`; validation then rejects it for the missing input.
    const first = await buildTransfer(
      user,
      [funding, l2Output(user, 0x33, 50_000_000n)],
      60_000_000n,
      node.config,
    );

    expect((await submit(node, first.txCbor)).status).toBe(202);
    await expectSpent(node, second, {
      reason: "claimed",
      spentBy: first.txIdHex,
    });

    await node.drain();
    expect(await statusOf(node, first.txId)).toBe("rejected");
    expect((await submit(node, second.txCbor)).status).toBe(202);
    await node.drain();
    expect(await statusOf(node, second.txId)).toBe("accepted");
    await expectNoClaims(node);
  });

  it("admits a child of a pending parent and refuses its sibling", async () => {
    const { parent, child, sibling } = await buildForkedChain();
    const node = await startNode();

    expect((await submit(node, parent.txCbor)).status).toBe(202);
    // The parent's output is not in the ledger yet, but a pending tx
    // produces it.
    expect((await submit(node, child.txCbor)).status).toBe(202);
    await expectSpent(node, sibling, {
      reason: "claimed",
      spentBy: child.txIdHex,
    });

    await node.drain();
    expect(await statusOf(node, parent.txId)).toBe("accepted");
    expect(await statusOf(node, child.txId)).toBe("accepted");
    await expectNoClaims(node);
  });

  it("refuses an input the ledger does not hold and no pending tx produces", async () => {
    const node = await startNode();
    await warmCache(node);
    const unknown = l2Output(user, 0x32, 30_000_000n);
    const spender = await buildTransfer(
      user,
      [unknown],
      10_000_000n,
      node.config,
    );

    await expectSpent(node, spender, { reason: "not_in_ledger" });
    // A deposit landing later marks its key stale: the first submit refuses
    // with 503 E_LEDGER_VIEW_RELOADING and triggers a coalesced cache refresh;
    // the retry admits cleanly without needing a validation batch.
    await node.seedLedger([unknown]);
    const reloading = await submit(node, spender.txCbor);
    expect(reloading.status).toBe(503);
    expect(reloading.body).toMatchObject({
      error: "E_LEDGER_VIEW_RELOADING",
      txId: spender.txIdHex,
    });
    await vi.waitFor(
      async () => {
        expect((await submit(node, spender.txCbor)).status).toBe(202);
      },
      { timeout: 2_000 },
    );
    await node.drain();
    expect(await statusOf(node, spender.txId)).toBe("accepted");
  });

  it("during canonicalSuspended keeps existing UTxOs at 202 while refusing absent inputs with 503 so bogus chains cannot poison producer, and refuses all non-pending inputs during marked.all", async () => {
    const { parent, child, sibling } = await buildForkedChain();
    const node = await startNode();
    await warmCache(node);

    const bogusParent = await buildTransfer(
      user,
      [l2Output(user, 0x39, 50_000_000n)],
      10_000_000n,
      node.config,
    );

    // Simulate canonical recompute window (`canonicalSuspended = true`).
    const recovery = await node.run(
      Effect.flatMap(MempoolLedgerCache, (cache) => cache.retireCanonicalEpoch),
    );

    // 1. Nonexistent/already-rejected input -> 503 Retry-After: 1, NOT 202,
    // and ZERO claims/producer entries indexed.
    const bogusReply = await submitTx(node.url, bogusParent.txCbor);
    expect(bogusReply.status).toBe(503);
    expect(bogusReply.headers.get("retry-after")).toBe("1");
    expect(JSON.parse(bogusReply.body.toString())).toMatchObject({
      error: "E_LEDGER_VIEW_RELOADING",
      txId: bogusParent.txIdHex,
    });
    await expectNoClaims(node);

    // 2. Existing known-present UTxO (`funding`) -> still 202 during recompute!
    expect((await submit(node, parent.txCbor)).status).toBe(202);
    // 3. Chained child spending pending parent's output -> 202!
    expect((await submit(node, child.txCbor)).status).toBe(202);
    // 4. Double-spend of claimed output -> definite 409 beats 503!
    await expectSpent(node, sibling, {
      reason: "claimed",
      spentBy: child.txIdHex,
    });

    // Complete recovery with a keyed no-op repair, then mark `all` stale.
    await node.run(
      recovery.runRecovery(Effect.void, Effect.void, () => ({
        keys: new Set(),
        spendable: new Map(),
      })),
    );
    await node.run(markMempoolLedgerStale(node.globals, "all"));

    // During `marked.all`, even an existing unpending input returns 503 and
    // triggers a coalesced `refreshStale` so retries self-heal without livelock.
    const secondFunding = l2Output(user, 0x41, 40_000_000n);
    await node.seedLedger([secondFunding]);
    const txOnSecond = await buildTransfer(
      user,
      [secondFunding],
      10_000_000n,
      node.config,
    );
    expect((await submit(node, txOnSecond.txCbor)).status).toBe(503);
    await vi.waitFor(
      async () => {
        expect((await submit(node, txOnSecond.txCbor)).status).toBe(202);
      },
      { timeout: 2_000 },
    );

    await node.drain();
    expect(await statusOf(node, parent.txId)).toBe("accepted");
    expect(await statusOf(node, child.txId)).toBe("accepted");
    expect(await statusOf(node, txOnSecond.txId)).toBe("accepted");
    await expectNoClaims(node);
  });

  it("releases the claims of a peer tx the processor forgets", async () => {
    const { parent, child, sibling } = await buildForkedChain();
    const node = await startNode();

    // A peer's tx may spend an output this node has not seen: it is
    // admitted, and claims that input.
    const offered = await signedPeerRequest(
      node.peerMultiaddr,
      PEER_TEST_TXS_PROTOCOL,
      [child.txCbor],
      sender.signer,
    );
    expect(JSON.parse(offered.body.toString())).toMatchObject({ admitted: 1 });
    await expectSpent(node, sibling, {
      reason: "claimed",
      spentBy: child.txIdHex,
    });

    // Its parent is unknown here, so the processor forgets it.
    await node.drain();
    expect(await statusOf(node, child.txId)).toBeUndefined();
    await expectSpent(node, sibling, { reason: "not_in_ledger" });

    expect((await submit(node, parent.txCbor)).status).toBe(202);
    expect((await submit(node, sibling.txCbor)).status).toBe(202);
    await node.drain();
    expect(await statusOf(node, sibling.txId)).toBe("accepted");
    await expectNoClaims(node);
  });

  it("never refuses a peer tx for its inputs", async () => {
    const node = await startNode();
    const { first, second } = await doubleSpend(node);

    expect((await submit(node, first.txCbor)).status).toBe(202);
    const offered = await signedPeerRequest(
      node.peerMultiaddr,
      PEER_TEST_TXS_PROTOCOL,
      [second.txCbor],
      sender.signer,
    );
    expect(JSON.parse(offered.body.toString())).toEqual({
      admitted: 1,
      duplicates: 0,
      refused: 0,
    });

    await node.drain();
    expect(await statusOf(node, first.txId)).toBe("accepted");
    await expectNoClaims(node);
  });

  it("answers while Phase B holds its lock", async () => {
    const node = await startNode();
    await warmCache(node);
    const { first, second } = await doubleSpend(node);
    const unknown = await buildTransfer(
      user,
      [l2Output(user, 0x33, 30_000_000n)],
      10_000_000n,
      node.config,
    );

    // Every submit runs while the lock is held; one that waited for it
    // would never answer, and the race below would end on the timer.
    const statuses = await node.run(
      Effect.flatMap(MempoolLedgerCache, (cache) =>
        cache.withPhaseBLock(
          Effect.promise(() =>
            Promise.race([
              (async () => [
                (await submit(node, first.txCbor)).status,
                (await submit(node, second.txCbor)).status,
                (await submit(node, unknown.txCbor)).status,
              ])(),
              new Promise<string>((resolve) =>
                setTimeout(() => resolve("blocked"), 10_000),
              ),
            ]),
          ),
        ),
      ),
    );
    expect(statuses).toEqual([202, 409, 409]);

    await node.drain();
    expect(await statusOf(node, first.txId)).toBe("accepted");
  });
});
