/**
 * Admission through the production queue processor while withdrawal orders are
 * pending: an order holds back only the output it would really pay out.
 */
import { signedWithdrawal } from "@al-ft/midgard-sdk/test-support/signed-withdrawal";
import {
  CML,
  Emulator,
  generateSeedPhrase,
  Lucid,
} from "@lucid-evolution/lucid";
import { afterEach, expect, it } from "vitest";

import { TxRejectionsDB, WithdrawalsDB } from "../src/database/index.js";
import { ADMISSION_REJECT_CODE_PENDING_WITHDRAWAL_INPUT } from "../src/fibers/tx-queue-processor.classify-plutus-evaluation-failure.js";
import { signedWithdrawalEntry } from "./database.test/fixtures.events.js";
import { testWrite } from "./helpers/driver-recompute.js";
import { insertWithdrawals } from "./helpers/event-rows.js";
import {
  buildTransfer,
  type L2Output,
  operatorFromSeed,
  type PeerNode,
  startShardNode,
  submitTx,
} from "./helpers/l2-peer-node.js";

const OWNER_SEED = 0x31;
let node: PeerNode | undefined;

afterEach(async () => {
  await node?.close();
  node = undefined;
});

it("refuses a spend only of an output its owner is withdrawing", async () => {
  const operator = operatorFromSeed(generateSeedPhrase());
  const shard = await startShardNode({
    operator,
    activeOperators: [operator.keyHash],
    lucid: await Lucid(new Emulator([]), "Custom"),
  });
  node = shard;

  // Anybody can sign an order that names somebody else's output.
  const hostile = [0x01, 0x02].map((byte) =>
    signedWithdrawal({
      txId: Buffer.alloc(32, byte).toString("hex"),
      signer: 0x77,
      holder: OWNER_SEED,
    }),
  );
  const own = signedWithdrawal({ txId: "02".repeat(32), signer: OWNER_SEED });
  const owner = {
    ...operator,
    address: own.holderAddress,
    paymentKey: CML.PrivateKey.from_normal_bytes(
      Buffer.alloc(32, OWNER_SEED),
    ).to_bech32(),
  };
  const outputs = hostile.map(
    ({ order, output }, index): L2Output => ({
      txHash: Buffer.alloc(32, index + 1).toString("hex"),
      outputIndex: 0,
      outrefCbor: order.ledgerOutRef,
      outputCbor: output,
      address: owner.address,
      assets: { lovelace: 7_000_000n },
    }),
  );
  await shard.seedLedger(outputs);

  const postOrders = async (entries: readonly WithdrawalsDB.Entry[]) => {
    await shard.run(testWrite(insertWithdrawals(entries)));
    WithdrawalsDB.invalidatePendingWithdrawalsCache();
  };
  const spend = async (output: L2Output) => {
    const { txId, txCbor } = await buildTransfer(
      owner,
      [output],
      3_000_000n,
      shard.config,
    );
    expect((await submitTx(shard.url, txCbor)).status).toBe(202);
    await shard.drain();
    return (await shard.run(TxRejectionsDB.retrieveByTxId(txId))).map(
      (rejection) => rejection.reject_code,
    );
  };

  await postOrders(
    hostile.map((order, index) =>
      signedWithdrawalEntry(`hostile-${index}`, order),
    ),
  );
  expect(await spend(outputs[0]!)).toEqual([]);
  expect(await shard.mempool()).toHaveLength(1);

  // The owner's order arrives after the first batch read the pending set.
  await postOrders([signedWithdrawalEntry("own", own)]);
  expect(await spend(outputs[1]!)).toEqual([
    ADMISSION_REJECT_CODE_PENDING_WITHDRAWAL_INPUT,
  ]);
  expect(await shard.mempool()).toHaveLength(1);
});
