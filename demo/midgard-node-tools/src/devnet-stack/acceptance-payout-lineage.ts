import { assetsEqual, normalizeAssets } from "@al-ft/midgard-core/assets";
import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { CML, Data, datumToHash } from "@lucid-evolution/lucid";
import { addressDataToBech32 } from "mg-sequencer/commands/withdrawal-utils";

import { traceAcceptanceOrderSuccessors } from "./acceptance-payout-order.js";
import { decodeAcceptanceCanonicalTransaction as canonical } from "./acceptance-payout-transaction.js";
import {
  type AcceptanceOutRef,
  acceptanceOutRefKey,
  type AcceptancePayoutConfig,
  type AcceptancePayoutInput,
  type AcceptancePayoutProof,
  type AcceptanceTransaction,
  requireAcceptance,
} from "./acceptance-payout-types.js";

const numberIndex = (index: bigint, count: number) => {
  requireAcceptance(
    index >= 0n && index < BigInt(count),
    "redeemer index outside exact canonical list",
  );
  return Number(index);
};
const redeemer = (
  tx: AcceptanceTransaction,
  tag: CML.RedeemerTag,
  index: number,
) => {
  const key = `${tag}:${index}`;
  const raw = tx.redeemers.get(key);
  requireAcceptance(raw !== undefined, "missing exact purpose/index redeemer");
  return raw!;
};
const inputIndex = (tx: AcceptanceTransaction, ref: AcceptanceOutRef) => {
  const index = tx.inputs.findIndex(
    (input) => acceptanceOutRefKey(input) === acceptanceOutRefKey(ref),
  );
  requireAcceptance(
    index >= 0,
    "transaction does not consume exact preceding outref",
  );
  return index;
};

/** Pure verification of a 1-tx direct withdrawal settlement lineage. */
export const verifyAcceptancePayoutLineage = (
  input: AcceptancePayoutInput,
  config: AcceptancePayoutConfig,
): AcceptancePayoutProof => {
  for (const hash of [
    config.withdrawalPolicyId,
    config.withdrawalRetirementScriptHash,
  ])
    requireAcceptance(
      /^[0-9a-f]{56}$/u.test(hash),
      "invalid deployment policy",
    );
  requireAcceptance(
    config.confirmationDepth > 0n,
    "invalid confirmation depth",
  );
  requireAcceptance(
    Number.isSafeInteger(config.maxLineageTransactions) &&
      config.maxLineageTransactions >= 2 &&
      2 + (input.orderSuccessors?.length ?? 0) <= config.maxLineageTransactions,
    "lineage exceeds explicit transaction bound",
  );
  const record = input.record;
  const eventId = Data.from(record.withdrawalEventId, SDK.OutputReference);
  const eventKey = datumToHash(Data.to(eventId, SDK.OutputReference));
  const eventRef = {
    txHash: eventId.transactionId,
    outputIndex: Number(eventId.outputIndex),
  };
  requireAcceptance(
    Number.isSafeInteger(eventRef.outputIndex) && eventRef.outputIndex >= 0,
    "invalid event nonce index",
  );
  const order = canonical(input.order, config);
  requireAcceptance(
    order.txHash === record.txHash,
    "journal hash is not original Order transaction",
  );
  inputIndex(order, eventRef);
  const orderUnit = config.withdrawalPolicyId + eventKey;
  const orders = order.outputs.flatMap((output, index) =>
    output.assets[orderUnit] === undefined ? [] : [index],
  );
  requireAcceptance(orders.length === 1, "Order NFT has no unique output");
  const orderIndex = orders[0]!;
  const orderOutput = order.outputs[orderIndex]!;
  requireAcceptance(
    orderOutput.assets[orderUnit] === 1n &&
      orderOutput.address === config.withdrawalAddress &&
      orderOutput.datum !== undefined &&
      orderOutput.datumHash === undefined,
    "Order NFT address/datum/quantity mismatch",
  );
  const node = Data.from(orderOutput.datum!, SDKUsers.EventHistoryNode);
  requireAcceptance(
    typeof node.position === "object" &&
      node.position.Key[0] === eventKey &&
      typeof node.payload === "object" &&
      "Order" in node.payload,
    "Order datum is not exact event node",
  );
  const facts = node.payload.Order.facts;
  requireAcceptance(
    facts.event_id.transactionId === eventId.transactionId &&
      facts.event_id.outputIndex === eventId.outputIndex,
    "Order facts event id mismatch",
  );
  let payloadCbor: string;
  if ("Inline" in facts.location)
    payloadCbor = plutusConstrFieldCbor(orderOutput.datum!, [3, 0, 2, 0]);
  else {
    const external = input.externalDatum;
    requireAcceptance(
      typeof external === "string" &&
        external.length / 2 <= config.maxTransactionBytes &&
        datumToHash(external) === facts.location.External.storage_datum_hash,
      "missing or unbound retained external payload",
    );
    const retained = Data.from(external!, SDKUsers.EventHistoryData);
    requireAcceptance(
      retained.event_key === eventKey,
      "external datum event key mismatch",
    );
    payloadCbor = plutusConstrFieldCbor(external!, [1]);
  }
  const payload = Data.from(payloadCbor, SDKUsers.EventHistoryPayload);
  requireAcceptance(
    "WithdrawalPayload" in payload,
    "Order payload is not Withdrawal",
  );
  const event = payload.WithdrawalPayload.event;
  const body = event.info.body;
  requireAcceptance(
    event.id.transactionId === eventId.transactionId &&
      event.id.outputIndex === eventId.outputIndex &&
      event.info.validity === "WithdrawalIsValid",
    "withdrawal event identity/validity mismatch",
  );
  const assets = normalizeAssets(
    Object.fromEntries(
      Object.entries(record.l2Value).map(([unit, amount]) => {
        requireAcceptance(
          /^(?:0|[1-9][0-9]*)$/u.test(amount),
          "journal value is not a natural decimal",
        );
        return [unit, BigInt(amount)];
      }),
    ),
  );
  requireAcceptance(
    assetsEqual(SDKUsers.valueToAssets(body.l2_value), assets) &&
      addressDataToBech32(config.network, body.l1_address) ===
        record.l1Address &&
      `${body.l2_outref.transactionId}#${body.l2_outref.outputIndex}` ===
        record.l2OutRef,
    "withdrawal body does not match exact journey intent",
  );

  const orderRef = { txHash: order.txHash, outputIndex: orderIndex };
  const orderUpdates = traceAcceptanceOrderSuccessors(
    order,
    orderIndex,
    eventKey,
    config,
    input.orderSuccessors ?? [],
  );
  const currentOrder = orderUpdates.current;

  const settle = canonical(input.settlement, config);
  requireAcceptance(
    settle.txHash !== order.txHash &&
      !orderUpdates.lineage.some((item) => item.txHash === settle.txHash),
    "duplicate canonical settlement transaction",
  );
  const orderInputIndex = inputIndex(settle, currentOrder);
  requireAcceptance(
    settle.mint[orderUnit] === -1n &&
      !settle.outputs.some((out) => out.assets[orderUnit] !== undefined),
    "direct settlement does not burn exact withdrawal Order NFT",
  );
  const retirementIndex = settle.withdrawals.indexOf(
    config.withdrawalRetirementScriptHash,
  );
  requireAcceptance(
    retirementIndex >= 0,
    "direct settlement missing withdrawal history retirement observer",
  );
  const retirementArgs = Data.from(
    redeemer(settle, CML.RedeemerTag.Reward, retirementIndex),
    SDKUsers.EventHistoryRetirementArgs,
  );
  requireAcceptance(
    "SettleWithdrawals" in retirementArgs.action,
    "direct settlement observer action is not SettleWithdrawals",
  );
  const batch = retirementArgs.action.SettleWithdrawals;
  const removedInputIndices = batch.segments.flatMap(
    (segment) => segment.removed_input_indices,
  );
  requireAcceptance(
    removedInputIndices.length === batch.items.length,
    "direct settlement removed_input_indices/items length mismatch",
  );
  const matches = removedInputIndices.flatMap((idx, position) =>
    idx === BigInt(orderInputIndex) ? [position] : [],
  );
  requireAcceptance(
    matches.length === 1,
    "direct settlement redeemer does not bind exact Order input",
  );
  const item = batch.items[matches[0]!]!;
  requireAcceptance(
    item.purpose === "DirectPayout",
    "direct settlement item purpose is not DirectPayout",
  );
  const outputIndex = numberIndex(
    item.funds_output_index,
    settle.outputs.length,
  );
  const output = settle.outputs[outputIndex]!;
  requireAcceptance(
    output.address === record.l1Address &&
      assetsEqual(output.assets, assets) &&
      output.scriptRef === undefined,
    "beneficiary address/full value/reference script mismatch",
  );
  const datum = body.l1_datum;
  let expectedDatum: string | undefined;
  let expectedDatumHash: string | undefined;
  if (typeof datum === "object" && "InlineDatum" in datum)
    expectedDatum = plutusConstrFieldCbor(payloadCbor, [0, 1, 0, 4, 0]);
  if (typeof datum === "object" && "DatumHash" in datum)
    expectedDatumHash = datum.DatumHash.hash;
  requireAcceptance(
    output.datum === expectedDatum && output.datumHash === expectedDatumHash,
    "beneficiary exact datum mismatch",
  );
  return {
    eventId: record.withdrawalEventId,
    eventKey,
    order: orderRef,
    currentOrder,
    beneficiary: { txHash: settle.txHash, outputIndex },
    address: record.l1Address,
    assets,
    ...(expectedDatum === undefined ? {} : { datum: expectedDatum }),
    ...(expectedDatumHash === undefined
      ? {}
      : { datumHash: expectedDatumHash }),
    lineage: [
      { phase: "order", txHash: order.txHash },
      ...orderUpdates.lineage,
      { phase: "settle", txHash: settle.txHash },
    ],
  };
};
