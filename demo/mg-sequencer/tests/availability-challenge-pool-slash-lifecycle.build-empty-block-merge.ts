import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import {
  credentialToAddress,
  Data,
  getAddressDetails,
  keyHashToCredential,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { expect } from "vitest";

import {
  inline,
  type Measurement,
  nodeOf,
} from "./availability-challenge-pool-slash-lifecycle.submit-built.js";
import { TEST_AVAILABILITY_PARAMETERS as parameters } from "./helpers/availability-challenge.js";
import {
  AVAILABILITY_PROFILE,
  type AvailabilityFixture,
  referenceAt,
} from "./helpers/availability-challenge-emulator.js";

/**
 * A hand-built merge of the queue head into the confirmed state. The fixture
 * block carries no withdrawals or forced transactions, so
 * `merge_to_confirmed_state` requires `mmr_append_witness == None` and leaves
 * `event_blocks_count` / `mmr_root` unchanged. Outputs: the continued root (0),
 * an outref-tagged producer reimbursement (1) when permissionless, then change.
 */
export const buildEmptyBlockMerge = async (
  f: AvailabilityFixture,
  queue: UTxO,
) => {
  const [root] = await f.lucid.utxosAtWithUnit(
    f.contracts.stateQueue.spendingScriptAddress,
    f.rootUnit,
  );
  if (!root) throw new Error("Missing confirmed-state root");
  const rootView = Effect.runSync(SDK.getLinkedListNodeViewFromUTxO(root));
  const queueView = Effect.runSync(SDK.getLinkedListNodeViewFromUTxO(queue));
  const header = nodeOf(queue).header;
  const confirmed = Data.castFrom(rootView.data, SDK.ConfirmedState);
  const continued: SDK.ConfirmedState = {
    headerHash: f.target.headerHash,
    prevHeaderHash: confirmed.headerHash,
    utxoRoot: header.utxosRoot,
    startTime: confirmed.startTime,
    endTime: header.endTime,
    protocolVersion: header.protocolVersion,
    eventBlocksCount: confirmed.eventBlocksCount,
    mmrRoot: confirmed.mmrRoot,
  };
  const continuedDatum = SDK.encodeLinkedListNodeView({
    ...rootView,
    next: queueView.next,
    data: SDK.castConfirmedStateToData(
      continued,
    ) as SDK.LinkedListNodeView["data"],
  });
  const mergeYield = f.reference("state-queue merge withdrawal");
  const references = [
    f.correctionLockUtxo,
    mergeYield,
    f.reference("state-queue spending"),
    f.reference("state-queue minting"),
  ];
  const walletPkh = getAddressDetails(await f.lucid.wallet().address())
    .paymentCredential?.hash;
  const producerSigns = walletPkh === header.operatorVkey;
  const reimbursementLovelace =
    queue.assets.lovelace > SDKStateQueue.MERGE_BOUNTY_CAP_LOVELACE
      ? queue.assets.lovelace - SDKStateQueue.MERGE_BOUNTY_CAP_LOVELACE
      : 0n;
  let tx = f.lucid
    .newTx()
    .validFrom(f.emulator.now())
    .collectFrom(
      [root, queue],
      Data.to("LinkedListMutation", SDKStateQueue.StateQueueSpendRedeemer),
    )
    .readFrom(references)
    .pay.ToContract(root.address, inline(continuedDatum), root.assets);
  if (producerSigns) {
    tx = tx.addSignerKey(header.operatorVkey);
  } else {
    const funding = (await f.lucid.wallet().getUtxos()).find(
      (utxo) =>
        Object.keys(utxo.assets).length === 1 &&
        utxo.assets.lovelace >= 5_000_000n,
    );
    if (funding !== undefined) {
      tx = tx.collectFrom([funding]);
    }
    tx = tx.pay.ToAddressWithData(
      credentialToAddress("Preprod", keyHashToCredential(header.operatorVkey)),
      inline(Data.to(SDK.outputReferenceFromUTxO(queue), SDK.OutputReference)),
      { lovelace: reimbursementLovelace },
    );
  }
  tx = tx
    .mintAssets({ [f.queueUnit]: -1n }, (ctx) =>
      Data.to(
        {
          MergeToConfirmedStateV1: {
            yield_to_ref_input_index: referenceAt(ctx, mergeYield),
            header_node_key: f.target.headerHash,
            confirmed_state_input_outref: SDK.outputReferenceFromUTxO(root),
            confirmed_state_output_index: 0n,
            mmr_append_witness: null,
            producer_reimbursement_output_index: producerSigns ? null : 1n,
          },
        },
        SDKStateQueue.StateQueueRedeemer,
      ),
    )
    .withdraw(
      SDK.scriptRewardAddress(
        "Preprod",
        f.contracts.stateQueue.yields.merge.withdrawalScript,
      ),
      0n,
      Data.void(),
    );
  return { tx, root, continued, continuedDatum };
};

/** Advances the emulator to the block's merge maturity. */
export const advanceToMaturity = (f: AvailabilityFixture, queue: UTxO) => {
  const matureAt =
    nodeOf(queue).header.endTime +
    BigInt(AVAILABILITY_PROFILE.timing.block_maturity_ms);
  f.advanceToMs(matureAt);
  expect(BigInt(f.emulator.now())).toBeGreaterThanOrEqual(matureAt);
};

/**
 * Checks a landed production timeout: the exact fee `feePart + c`, the ONE
 * merged challenger output, the pool continuing with `pool_in - taken` and its
 * datum, and no change output.
 */
export const expectTimeoutArithmetic = (
  f: AvailabilityFixture,
  built: SDKDa.BuiltDaAvailabilityTransaction,
  landed: { outputs: UTxO[]; measurement: Measurement },
  legs: { pool: UTxO; terminal: UTxO },
  expected: { taken: bigint; feePart: bigint; payout: bigint },
) => {
  const remaining = Data.from(
    legs.terminal.datum!,
    SDKDa.DaAvailabilityTerminalAccumulatorDatum,
  ).remaining_challenger_lovelace;
  const slash = SDKDa.planDaBondPoolSlash({
    poolLovelace: legs.pool.assets.lovelace,
    parameters,
  });
  expect({
    taken: slash.taken,
    feePart: slash.feePart,
    payout: slash.payout,
  }).toEqual(expected);
  // The builder's planned challenger fee `c`, from its own fee split.
  const c = built.feeLovelace - built.timeoutFeePartLovelace!;
  expect(landed.measurement.fee).toBe(expected.feePart + c);
  expect(built.timeoutFeePartLovelace).toBe(expected.feePart);
  expect(c).toBeGreaterThanOrEqual(0n);
  expect(c).toBeLessThanOrEqual(parameters.max_timeout_fee_lovelace);
  // No change output: root, lock, challenger, pool, rent and nothing else.
  expect(landed.measurement.outputs).toBe(5);
  expect(built.expectedOutputs).toHaveLength(5);
  const [root, lock, challenger, pool, rent] = landed.outputs;
  expect(root!.assets).toEqual(f.rootUtxo.assets);
  expect(lock!.datum).toBe(Data.to("Idle", SDK.CorrectionLockDatum));
  expect(challenger!.address).toBe(f.challenger.address);
  expect(challenger!.assets).toEqual({
    lovelace:
      remaining - c + parameters.challenge_record_lovelace + expected.payout,
  });
  expect(
    landed.outputs.filter((u) => u.address === f.challenger.address),
  ).toHaveLength(1);
  expect(pool!.address).toBe(legs.pool.address);
  expect(pool!.assets).toEqual({
    ...legs.pool.assets,
    lovelace: legs.pool.assets.lovelace - expected.taken,
  });
  expect(pool!.datum).toBe(legs.pool.datum);
  expect(rent!.address).toBe(f.responder.address);
  return c;
};
