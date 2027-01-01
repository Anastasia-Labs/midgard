import { crc32 } from "node:zlib";

import type { OutRef } from "@al-ft/midgard-l1-follower";
import { cbor } from "@al-ft/midgard-l1-follower/testing";
import { WATCHER_QUEUE_CHECKPOINTS_TABLE } from "@al-ft/midgard-replica/l1-follower";
import { CML } from "@lucid-evolution/lucid";
import { expect, it } from "vitest";

import {
  D,
  harness,
  okValue,
  T,
  X,
} from "../support/l1-follower-raw-reads-fixture.js";
import {
  commitTx,
  initTx,
  queueState,
  scriptAddress,
} from "../support/l1-follower-state-queue-traffic.js";

/**
 * A payment to a Byron address with an attribute key no era defines. The
 * ledger keeps such attributes unparsed, and CML refuses to decode any body
 * that holds the output. It must not affect the outputs beside it.
 */
const payload = cbor.array(
  cbor.bytes(Buffer.alloc(28, 0x5a)),
  cbor.map([cbor.uint(5), cbor.bytes(Buffer.of(0x00))]),
  cbor.uint(0),
);
const unreadable = {
  address: cbor.array(
    cbor.tag(24, cbor.bytes(payload)),
    cbor.uint(crc32(payload)),
  ),
  lovelace: 1_000_000n,
};

it("applies a commit that spends other outputs of such a payment, and reads them back", async () => {
  expect(() => CML.Address.from_raw_bytes(unreadable.address)).toThrow();
  const h = await harness();
  const landed = await h.forward([
    {
      inputs: [h.chain.outsideInput()],
      outputs: [
        unreadable,
        { address: T, lovelace: 4_000_000n },
        { address: X, lovelace: 5_000_000n },
      ],
      nonce: h.chain.nonce(),
    },
  ]);
  const at = (index: number): OutRef => ({
    txHash: Buffer.from(landed.hashes[0]!, "hex"),
    index,
  });
  await h.forward([initTx(D)]);
  const commit = commitTx(queueState(h.chain, D)!, D, at(2));
  const committed = await h.forward([
    { ...commit, inputs: [...commit.inputs, at(1)] },
  ]);
  const { resolvedInputs } = okValue(
    await h.reads().rawTransaction(committed.hashes[0]!, committed.point),
  );
  expect(resolvedInputs.map(({ outRef }) => outRef)).toEqual(
    expect.arrayContaining([
      `${landed.hashes[0]!}#1`,
      `${landed.hashes[0]!}#2`,
    ]),
  );
});

it("applies such a payment that also pays the state-queue address, and records the commits after it", async () => {
  const h = await harness();
  await h.forward([initTx(D)]);
  const paid = await h.forward([
    {
      inputs: [h.chain.outsideInput()],
      outputs: [
        unreadable,
        { address: scriptAddress(D.stateQueueSpend), lovelace: 2_000_000n },
      ],
      nonce: h.chain.nonce(),
    },
    commitTx(queueState(h.chain, D)!, D),
  ]);
  const next = await h.forward([commitTx(queueState(h.chain, D)!, D)]);
  const checkpoints = await h.store.transaction("read", (tx) =>
    tx.query(
      `SELECT tx_hash, failure FROM ${WATCHER_QUEUE_CHECKPOINTS_TABLE} ORDER BY block_slot`,
    ),
  );
  expect(
    checkpoints
      .slice(1)
      .map(({ tx_hash, failure }) => [
        Buffer.from(tx_hash as Uint8Array).toString("hex"),
        failure,
      ]),
  ).toEqual([
    [paid.hashes[1], null],
    [next.hashes[0], null],
  ]);
});
