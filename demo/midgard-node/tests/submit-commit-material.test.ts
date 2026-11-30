/**
 * The commit material of a submitted tx, on a real database through
 * `/submit` and the production queue processor: once the tx is accepted, its
 * stored delta holds the material its submit check derived.
 */
import { MIDGARD_CONSENSUS_PROFILE } from "@al-ft/midgard-core/consensus-profile";
import { Emulator, generateSeedPhrase, Lucid } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { afterEach, expect, it } from "vitest";

import { MempoolTxDeltasDB } from "../src/database/index.js";
import {
  candidateOfEncodedMaterial,
  decodeCommitMaterial,
} from "../src/mpf/commit-material.js";
import { encodeTransactionRootValue } from "../src/mpf/ledger-hydration.js";
import { WriteBehind } from "../src/services/write-behind.summarize-write-behind-telemetry.js";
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

  const stored = await node.run(
    Effect.gen(function* () {
      yield* Effect.flatMap(WriteBehind, (writeBehind) => writeBehind.flushNow);
      return (yield* MempoolTxDeltasDB.retrieveWithMaterial([
        transfer.txId,
      ])).get(transfer.txIdHex);
    }),
  );
  const material = decodeCommitMaterial(stored!.material!);
  expect(material?.rootValue).toEqual(
    encodeTransactionRootValue(transfer.txCbor, MIDGARD_CONSENSUS_PROFILE),
  );
  expect(
    candidateOfEncodedMaterial(stored!.material!, {
      txCbor: transfer.txCbor,
      arrivalSeq: 0n,
      createdAt: new Date(0),
    }).ledgerTx.txId,
  ).toEqual(transfer.txId);
  expect(material?.leaves).toHaveLength(stored!.produced.length);
});
