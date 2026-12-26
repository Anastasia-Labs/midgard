/**
 * The commit material of a submitted tx, on a real database through
 * `/submit` and the production queue processor: once the tx is accepted, its
 * stored delta holds the accepted certificate and the precomputed leaves.
 */
import { Emulator, generateSeedPhrase, Lucid } from "@lucid-evolution/lucid";
import { afterEach, expect, it } from "vitest";

import { MempoolTxDeltasDB } from "../src/database/index.js";
import { decodeAcceptedMaterial } from "../src/mpf/commit-material.js";
import { encodeTransactionRootValue } from "../src/mpf/ledger-hydration.js";
import {
  buildTransfer,
  l2Output,
  operatorFromSeed,
  type PeerNode,
  startShardNode,
  submitTx,
} from "./helpers/l2-peer-node.js";

const operator = operatorFromSeed(generateSeedPhrase());
const user = operatorFromSeed(generateSeedPhrase());
const funding = l2Output(user, 0x47, 50_000_000n);

let node: PeerNode | undefined;

afterEach(async () => {
  await node?.close();
  node = undefined;
});

it("stores a submitted tx's commit material with its delta once it is accepted", async () => {
  node = await startShardNode({
    operator,
    activeOperators: [operator.keyHash],
    lucid: await Lucid(new Emulator([]), "Custom"),
  });
  await node.seedLedger([funding]);
  const transfer = await buildTransfer(
    user,
    [funding],
    10_000_000n,
    node.config,
  );
  expect((await submitTx(node.url, transfer.txCbor)).status).toBe(202);
  await node.drain();

  const stored = (
    await node.run(MempoolTxDeltasDB.retrieveWithMaterial([transfer.txId]))
  ).get(transfer.txIdHex);
  const material = decodeAcceptedMaterial(
    stored!.material!,
    transfer.txCbor,
    stored!.spent,
  )!;
  expect(material.rootValue).toEqual(
    encodeTransactionRootValue(transfer.txCbor),
  );
  expect(material.spentOutRefHexes).toEqual(
    stored!.spent.map((ref) => ref.toString("hex")),
  );
  expect(material.fee).toBe(transfer.fee);
  expect(material.leaves).toHaveLength(stored!.produced.length);
});
