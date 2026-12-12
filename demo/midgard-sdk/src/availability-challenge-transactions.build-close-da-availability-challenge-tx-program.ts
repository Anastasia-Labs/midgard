import {
  Data,
  getAddressDetails,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";

import * as Availability from "./availability-challenge.js";
import {
  at,
  type CloseDaAvailabilityChallengeParams,
  coordinate,
  type DaAvailabilityDeployment,
  type DaAvailabilityExpectedOutput,
  datum,
  effect,
  fail,
  keyAddress,
  refKey,
  state,
} from "./availability-challenge-transactions.at.js";
import {
  assertChallengedNode,
  challenged,
} from "./availability-challenge-transactions.build-publish-da-availability-chunk-tx-program.js";
import {
  alignResources,
  complete,
} from "./availability-challenge-transactions.complete.js";
import {
  hub,
  mint,
  mintRefs,
  pay,
  queueUpdate,
  role,
  withYield,
} from "./availability-challenge-transactions.plan-da-availability-timeout.js";
import {
  assertCanonicalDaBondPoolDatum,
  DaBondPoolDatum,
  daBondPoolUnit,
} from "./da-bond-pool.js";
import { castStateQueueNodeToData } from "./ledger-state.js";
import {
  encodeLinkedListNodeView,
  type LinkedListNodeView,
} from "./linked-list.js";
import {
  requireInputIndex,
  requireReferenceInputIndex,
} from "./tx-context-redeemer.js";

/**
 * Close an attached published challenge by updating its queue node. A
 * detached challenge has no node and can close after any final settlement.
 * Both refund the remaining principal and record rent less the close fee.
 */
export const buildCloseDaAvailabilityChallengeTxProgram = (
  lucid: LucidEvolution,
  d: DaAvailabilityDeployment,
  p: CloseDaAvailabilityChallengeParams,
) =>
  effect(async () => {
    p = alignResources(lucid, p);
    const { record: r, terminal: term } = challenged(d, p.record, p.terminal);
    const queue = p.queue;
    if (term.detached !== (queue === undefined))
      fail("Only an attached terminal requires a queue input");
    if (
      (!term.detached && term.has_timed_out_tranche) ||
      term.next_tranche_index !==
        BigInt(r.commitment.tranche_descriptors.length)
    )
      fail("Challenge is not completely published and settled");
    if (term.remaining_challenger_lovelace <= p.feeLovelace)
      fail("Close fee must leave challenger reserve");
    const policy = d.contracts.availabilityChallenge.policyId;
    const refs = [...mintRefs(d, "close"), hub(d)];
    const inputs = [p.record, p.terminal];
    const outputs: DaAvailabilityExpectedOutput[] = [];
    let tx = lucid
      .newTx()
      .collectFrom([p.record], coordinate(p.record, policy))
      .collectFrom([p.terminal], coordinate(p.terminal, policy));
    if (queue) {
      const q = await state(queue, d);
      const node = assertChallengedNode(q, r);
      outputs.push({
        address: queue.address,
        assets: queue.assets,
        datum: encodeLinkedListNodeView({
          ...q.datum,
          data: castStateQueueNodeToData({
            ...node,
            availability_challenge: {
              Published: {
                terminal_commitment:
                  Availability.daAvailabilityPublishedTerminalCommitment(
                    r.commitment,
                  ),
              },
            },
          }) as LinkedListNodeView["data"],
        }),
      });
      refs.push(
        role(d, "state-queue spending", d.contracts.stateQueue.spendingScript),
      );
      inputs.push(queue);
      tx = tx.collectFrom([queue], queueUpdate(queue, policy, outputs[0]!, 0));
    }
    const refundIndex = outputs.length;
    outputs.push({
      address: keyAddress(lucid, r.challenger),
      assets: {
        lovelace:
          term.remaining_challenger_lovelace -
          p.feeLovelace +
          d.parameters.challenge_record_lovelace,
      },
    });
    tx = tx.readFrom(refs).mintAssets(
      {
        [policy + r.challenge_asset_name]: -1n,
        [policy +
        Availability.daAvailabilityTerminalAccumulatorAssetName(
          r.challenge_asset_name,
        )]: -1n,
      },
      mint(policy, (ctx) => ({
        CloseChallenge: {
          yield_to_ref_input_index: requireReferenceInputIndex(
            ctx,
            refs[2]!,
            "close yield",
          ),
          hub_oracle_ref_input_index: requireReferenceInputIndex(
            ctx,
            d.hubOracleRefInput,
            "hub",
          ),
          record_input_index: requireInputIndex(ctx, p.record, "record"),
          terminal_accumulator_input_index: requireInputIndex(
            ctx,
            p.terminal,
            "terminal",
          ),
          state_queue_input_index: queue
            ? requireInputIndex(ctx, queue, "queue")
            : -1n,
          state_queue_output_index: queue
            ? at(ctx, 0, outputs[0]!, "queue")
            : -1n,
          challenger_refund_output_index: at(
            ctx,
            refundIndex,
            outputs[refundIndex]!,
            "challenger refund",
          ),
        },
      })),
    );
    return complete(
      lucid,
      d,
      p,
      withYield(lucid, d, pay(tx, outputs), "close"),
      {
        action: "close",
        headerHash: r.commitment.header_hash,
        challengeAssetName: r.challenge_asset_name,
        inputs,
        refs,
        outputs,
      },
    );
  });

/**
 * The pooled DA bond input: the pool NFT exactly once beside lovelace, at a
 * script address whose payment credential is the pool policy (as
 * `get_authentic_pool_input` requires), with a canonical inline pool datum.
 */
export const authenticPool = (d: DaAvailabilityDeployment, u: UTxO) => {
  const policy = d.contracts.daBondPool.policyId;
  const unit = daBondPoolUnit(policy);
  const credential = getAddressDetails(u.address).paymentCredential;
  if (
    u.address !== d.contracts.daBondPool.spendingScriptAddress ||
    credential?.type !== "Script" ||
    credential.hash !== policy ||
    u.scriptRef != null ||
    u.datumHash != null ||
    u.assets[unit] !== 1n ||
    Object.keys(u.assets).some((k) => k !== "lovelace" && k !== unit)
  )
    fail(`Unauthentic DA bond pool input ${refKey(u)}`);
  const value = Data.from(datum(u), DaBondPoolDatum);
  assertCanonicalDaBondPoolDatum(value);
  return value;
};

export type TimeoutLeg = {
  readonly record: UTxO;
  readonly terminal: UTxO;
  readonly pool: UTxO;
  readonly feePart: bigint;
};
