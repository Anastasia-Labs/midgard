import {
  ActiveOperatorDatum,
  ActiveOperatorSpendRedeemer,
  encodeLinkedListNodeView,
  REGISTERED_OPERATORS_ROOT_ASSET_NAME,
  requireInputIndex,
  requireReferenceInputIndex,
  requireSpendRedeemerIndex,
  requireUniqueOutputIndex,
  SCHEDULER_ASSET_NAME,
  SchedulerDatum,
  SchedulerSpendRedeemer,
} from "@al-ft/midgard-sdk/core";
import { computeInactivityThreshold } from "@al-ft/midgard-sdk/operators";
import { TxOrderDatum } from "@al-ft/midgard-sdk/users";
import {
  type BuildTxWithRedeemer,
  Data,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { expect } from "vitest";

import { captureEmulatorSubmission } from "../emulator/measurement.js";
import { type ProvedDoubleSpendFixture } from "./double-spend.js";
import {
  activeOperatorDatumFromUtxo,
  cleanAdaOnlyWalletFeeInput,
  expectReferenceScriptOnlyTransaction,
  requireCurrentUnitUtxo,
} from "./wallet.js";

/**
 * A tx order the state-queue tail has not delivered (`inclusion_time` one past
 * the tail's end time), which every strike below cites. The fixture's tx-order
 * policy always succeeds, so the order is minted directly; the scheduler reads
 * only its policy token and its datum's `inclusion_time`.
 */
export const submitNeglectedFixtureTxOrder = async (
  fixture: ProvedDoubleSpendFixture,
  tailEndTimeMs: bigint,
): Promise<UTxO> => {
  const { txOrder } = fixture.contracts;
  const unit = toUnit(txOrder.policyId, "5e");
  const datum: TxOrderDatum = {
    event: {
      id: { transactionId: "5e".repeat(32), outputIndex: 0n },
      tx: {
        tx_id: "5f".repeat(32),
        transaction_commitment: "60".repeat(32),
        submitted_source: {
          compact_cbor: "",
          witness_set_compact_cbor: "",
          field_preimage_lengths_cbor: "",
        },
      },
    },
    inclusion_time: tailEndTimeMs + 1n,
    witness: "61".repeat(28),
    refund_address: {
      paymentCredential: { PublicKeyCredential: ["62".repeat(28)] },
      stakeCredential: null,
    },
    refund_datum: "NoDatum",
  };
  const signed = await (
    await fixture.funderLucid
      .newTx()
      .mintAssets({ [unit]: 1n }, Data.void())
      .pay.ToContract(
        txOrder.spendingScriptAddress,
        { kind: "inline", value: Data.to(datum, TxOrderDatum) },
        { lovelace: 5_000_000n, [unit]: 1n },
      )
      .attach.MintingPolicy(txOrder.mintingScript)
      .complete()
  ).sign
    .withWallet()
    .complete();
  await fixture.funderLucid.awaitTx(await signed.submit());
  return requireCurrentUnitUtxo({
    lucid: fixture.funderLucid,
    address: txOrder.spendingScriptAddress,
    unit,
    label: "neglected tx order",
  });
};

/**
 * Execute one real inactivity strike against the fixture's sole active
 * operator, citing `neglectedTxOrder` and optionally adding
 * `bondPaddingLovelace` to the continued active-operator node.
 */
export const submitFixtureInactivityStrike = async ({
  fixture,
  neglectedTxOrder,
  tailStateQueueUnit,
  tailEndTimeMs,
  expectedInputStrikes,
  bondPaddingLovelace = 0n,
}: {
  readonly fixture: ProvedDoubleSpendFixture;
  readonly neglectedTxOrder: UTxO;
  readonly tailStateQueueUnit: string;
  readonly tailEndTimeMs: bigint;
  readonly expectedInputStrikes: bigint;
  readonly bondPaddingLovelace?: bigint;
}): Promise<void> => {
  const { activeOperators, scheduler, stateQueue } = fixture.contracts;
  const operator = fixture.fraudulentHeader.operatorVkey;
  const schedulerUnit = toUnit(scheduler.policyId, SCHEDULER_ASSET_NAME);
  const currentScheduler = await requireCurrentUnitUtxo({
    lucid: fixture.funderLucid,
    address: scheduler.spendingScriptAddress,
    unit: schedulerUnit,
    label: "inactivity strike scheduler",
  });
  const currentActiveOperator = await requireCurrentUnitUtxo({
    lucid: fixture.funderLucid,
    address: activeOperators.spendingScriptAddress,
    unit: fixture.setup.activeOperatorNodeUnit,
    label: "inactivity strike active operator",
  });
  const activeOperatorsRoot = await requireCurrentUnitUtxo({
    lucid: fixture.funderLucid,
    address: activeOperators.spendingScriptAddress,
    unit: fixture.setup.activeOperatorsRootUnit,
    label: "inactivity strike active-operators root",
  });
  const registeredOperatorsRoot = await requireCurrentUnitUtxo({
    lucid: fixture.funderLucid,
    address: fixture.contracts.registeredOperators.spendingScriptAddress,
    unit: toUnit(
      fixture.contracts.registeredOperators.policyId,
      REGISTERED_OPERATORS_ROOT_ASSET_NAME,
    ),
    label: "inactivity strike registered-operators root",
  });
  const tailStateQueueNode = await requireCurrentUnitUtxo({
    lucid: fixture.funderLucid,
    address: stateQueue.spendingScriptAddress,
    unit: tailStateQueueUnit,
    label: "inactivity strike terminal state-queue node",
  });
  const schedulerDatum = Data.from(currentScheduler.datum!, SchedulerDatum);
  if (
    !(typeof schedulerDatum === "object" && "ActiveOperator" in schedulerDatum)
  ) {
    throw new Error("Inactivity strike expected an appointed scheduler.");
  }
  expect(schedulerDatum.ActiveOperator.operator).toBe(operator);
  const currentActiveDatum = await activeOperatorDatumFromUtxo(
    currentActiveOperator,
  );
  expect(currentActiveDatum.inactivity_strikes).toBe(expectedInputStrikes);

  const threshold = computeInactivityThreshold({
    shiftStartMs: BigInt(schedulerDatum.ActiveOperator.start_time),
    stateQueueTailEndTimeMs: tailEndTimeMs,
    neglectedEvent: { kind: "TxOrder", inclusionTimeMs: tailEndTimeMs + 1n },
  });
  if (threshold.kind !== "threshold") {
    throw new Error(
      "Inactivity strike threshold does not fall before the shift ends.",
    );
  }
  const inactivityThreshold = Number(threshold.thresholdMs);
  const firstValidSlot =
    fixture.funderLucid.unixTimeToSlot(inactivityThreshold) + 2;
  const slotsToAdvance = firstValidSlot - fixture.funderLucid.currentSlot();
  if (slotsToAdvance > 0) {
    fixture.emulator.awaitSlot(slotsToAdvance);
  }
  const validFrom = fixture.funderLucid.slotToUnixTime(
    fixture.funderLucid.currentSlot(),
  );
  const validTo = validFrom + 60_000;
  const nextShiftStart = BigInt(validTo - 1);
  const feeInput = await cleanAdaOnlyWalletFeeInput(
    fixture.proverLucid,
    "inactivity strike fee input",
  );
  const schedulerSpendRedeemer = ((ctx) =>
    Data.to(
      {
        scheduler_input_index: requireInputIndex(
          ctx,
          currentScheduler,
          "inactivity strike scheduler input",
        ),
        scheduler_output_index: requireUniqueOutputIndex(
          ctx.outputs,
          (output) => (output.assets[schedulerUnit] ?? 0n) === 1n,
          "inactivity strike scheduler output",
        ),
        advancing_approach: {
          RewindDueToSkippedOperator: {
            active_operators_root_ref_input_index: requireReferenceInputIndex(
              ctx,
              activeOperatorsRoot,
              "inactivity strike active-operators root",
            ),
            skipped_operator_node_input_index: requireInputIndex(
              ctx,
              currentActiveOperator,
              "inactivity strike active-operator input",
            ),
            active_operators_spend_redeemer_index: requireSpendRedeemerIndex(
              ctx,
              currentActiveOperator,
              "inactivity strike active-operator redeemer",
            ),
            state_queue_ref_input_index: requireReferenceInputIndex(
              ctx,
              tailStateQueueNode,
              "inactivity strike state-queue tail",
            ),
            hub_oracle_ref_input_index: requireReferenceInputIndex(
              ctx,
              fixture.setup.hubOracle,
              "inactivity strike hub oracle",
            ),
            m_active_operators_last_node_ref_input_index: null,
            registered_element_ref_input_index: requireReferenceInputIndex(
              ctx,
              registeredOperatorsRoot,
              "inactivity strike registered-operators root",
            ),
            neglected_user_event: {
              NeglectedTxOrder: {
                tx_order_ref_input_index: requireReferenceInputIndex(
                  ctx,
                  neglectedTxOrder,
                  "inactivity strike neglected tx order",
                ),
              },
            },
          },
        },
      } satisfies SchedulerSpendRedeemer,
      SchedulerSpendRedeemer,
    )) satisfies BuildTxWithRedeemer;
  const activeOperatorSpendRedeemer = ((ctx) =>
    Data.to(
      {
        StrikeForInactivity: {
          active_node_input_index: requireInputIndex(
            ctx,
            currentActiveOperator,
            "inactivity strike active-operator input",
          ),
          active_node_output_index: requireUniqueOutputIndex(
            ctx.outputs,
            (output) =>
              (output.assets[fixture.setup.activeOperatorNodeUnit] ?? 0n) ===
              1n,
            "inactivity strike active-operator output",
          ),
          operator,
          active_node_link: null,
          scheduler_input_index: requireInputIndex(
            ctx,
            currentScheduler,
            "inactivity strike scheduler input",
          ),
          scheduler_redeemer_index: requireSpendRedeemerIndex(
            ctx,
            currentScheduler,
            "inactivity strike scheduler redeemer",
          ),
          hub_oracle_ref_input_index: requireReferenceInputIndex(
            ctx,
            fixture.setup.hubOracle,
            "inactivity strike hub oracle",
          ),
        },
      } satisfies ActiveOperatorSpendRedeemer,
      ActiveOperatorSpendRedeemer,
    )) satisfies BuildTxWithRedeemer;
  const strikeReferenceInputs = [
    fixture.setup.hubOracle,
    activeOperatorsRoot,
    registeredOperatorsRoot,
    tailStateQueueNode,
    neglectedTxOrder,
    fixture.removalReferenceScriptPublications.published.activeOperatorsSpend,
    fixture.removalReferenceScriptPublications.published.schedulerSpend,
  ];
  const strikeUnsigned = await fixture.proverLucid
    .newTx()
    .collectFrom([feeInput])
    .collectFrom([currentScheduler], schedulerSpendRedeemer)
    .collectFrom([currentActiveOperator], activeOperatorSpendRedeemer)
    .readFrom(strikeReferenceInputs)
    .pay.ToContract(
      scheduler.spendingScriptAddress,
      {
        kind: "inline",
        value: Data.to(
          {
            ActiveOperator: {
              operator,
              start_time: nextShiftStart,
            },
          },
          SchedulerDatum,
        ),
      },
      currentScheduler.assets,
    )
    .pay.ToContract(
      activeOperators.spendingScriptAddress,
      {
        kind: "inline",
        value: encodeLinkedListNodeView({
          key: { Key: { key: operator } },
          next: "Empty",
          data: Data.castTo(
            {
              inactivity_strikes: expectedInputStrikes + 1n,
            },
            ActiveOperatorDatum,
          ),
        }),
      },
      {
        ...currentActiveOperator.assets,
        lovelace:
          (currentActiveOperator.assets.lovelace ?? 0n) + bondPaddingLovelace,
      },
    )
    .validFrom(validFrom)
    .validTo(validTo)
    .complete({ localUPLCEval: true });
  const strikeSigned = await strikeUnsigned.sign.withWallet().complete();
  const strikeCapture = await captureEmulatorSubmission(
    fixture.emulator,
    async () => {
      const txHash = await strikeSigned.submit();
      await fixture.proverLucid.awaitTx(txHash);
      return txHash;
    },
  );
  expectReferenceScriptOnlyTransaction({
    signed: strikeSigned,
    measurement: strikeCapture.measurement,
    expectedReferenceInputs: strikeReferenceInputs,
  });
};

/**
 * Add `bondPaddingLovelace` onto the fixture's active operator node via one
 * real `StrikeForInactivity` transition (whose on-chain validator allows
 * `lovelace_change >= 0`).
 */
export const padFixtureActiveOperatorBond = async (
  fixture: ProvedDoubleSpendFixture,
  bondPaddingLovelace: bigint,
): Promise<void> => {
  const tailStateQueueUnit =
    fixture.successors.at(-1)?.successorBlockUnit ??
    fixture.setup.stateQueueBlockUnit;
  const tailEndTimeMs = BigInt(
    fixture.successors.at(-1)?.header.endTime ??
      fixture.fraudulentHeader.endTime,
  );
  const neglectedTxOrder = await submitNeglectedFixtureTxOrder(
    fixture,
    tailEndTimeMs,
  );
  await submitFixtureInactivityStrike({
    fixture,
    neglectedTxOrder,
    tailStateQueueUnit,
    tailEndTimeMs,
    expectedInputStrikes: 0n,
    bondPaddingLovelace,
  });
};
