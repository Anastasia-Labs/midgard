import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { CML, Data } from "@lucid-evolution/lucid";
import { expect } from "vitest";

import {
  findRedeemerDataCbor,
  getRedeemerPointersInContextOrder,
} from "./helpers/redeemer-inspection.js";
import { decodeRedeemer } from "./reserve-payout-builders.submit-with-wallet.js";

type BatchRetirementLayout = {
  readonly hubRefInputIndex: bigint;
  readonly confirmedRefInputIndex: bigint;
  readonly segments: readonly SDKUsers.EventHistoryRemovalSegment[];
  readonly action: SDKUsers.EventHistoryBatchAction;
  readonly burnRedeemerIndex: bigint;
  readonly retirementWithdrawalRedeemerIndex: bigint;
  readonly listWithdrawalRedeemerIndex: bigint;
};

export const expectRetirementLayout = (
  built: SDKUsers.BuiltReservePayoutTx<BatchRetirementLayout>,
) => {
  const tx = built.tx.toTransaction();
  const pointers = getRedeemerPointersInContextOrder(tx);
  const retirement = decodeRedeemer<SDKUsers.EventHistoryRetirementArgs>(
    tx,
    pointers[Number(built.layout.retirementWithdrawalRedeemerIndex)]!,
    SDKUsers.EventHistoryRetirementArgs,
  );
  const observe = decodeRedeemer<SDKUsers.EventHistoryObserve>(
    tx,
    pointers[Number(built.layout.listWithdrawalRedeemerIndex)]!,
    SDKUsers.EventHistoryObserve,
  );
  expect(retirement).toEqual({
    hub_reference_index: built.layout.hubRefInputIndex,
    action: built.layout.action,
  });
  expect(observe).toEqual({
    Apply: {
      hub_reference_index: built.layout.hubRefInputIndex,
      operation: SDKUsers.eventHistoryRetirementOperation(built.layout.action),
    },
  });
  for (const segment of built.layout.segments) {
    for (const orderInputIndex of segment.removed_input_indices) {
      const spendCbor = findRedeemerDataCbor(tx, {
        tag: CML.RedeemerTag.Spend,
        index: orderInputIndex,
      });
      expect(Data.from(spendCbor!)).toBe(orderInputIndex);
    }
  }
  expect(tx.body().certs()?.len() ?? 0).toBe(0);
};

export const expectAbsorbRedeemerLayout = (
  built: SDKUsers.BuiltReservePayoutTx<SDKUsers.AbsorbDepositsBatchLayout>,
) => {
  expectRetirementLayout(built);
  expect("AbsorbDeposits" in built.layout.action).toBe(true);
  if (!("AbsorbDeposits" in built.layout.action)) return;
  expect(
    built.layout.action.AbsorbDeposits.consolidated_reserve_output_index,
  ).toBe(built.layout.consolidatedReserveOutputIndex);
};

export const expectSettleWithdrawalsRedeemerLayout = (
  built: SDKUsers.BuiltReservePayoutTx<SDKUsers.SettleWithdrawalsBatchLayout>,
) => {
  expectRetirementLayout(built);
  expect("SettleWithdrawals" in built.layout.action).toBe(true);
  if (built.layout.reserveObserverWithdrawalRedeemerIndex !== null) {
    const tx = built.tx.toTransaction();
    const pointers = getRedeemerPointersInContextOrder(tx);
    const observer = decodeRedeemer<SDK.ReserveObserverRedeemer>(
      tx,
      pointers[Number(built.layout.reserveObserverWithdrawalRedeemerIndex)]!,
      SDK.ReserveObserverRedeemer,
    );
    expect("DirectWithdrawal" in observer).toBe(true);
    if (!("DirectWithdrawal" in observer)) return;
    expect(observer.DirectWithdrawal.hub_ref_input_index).toBe(
      built.layout.hubRefInputIndex,
    );
    expect(observer.DirectWithdrawal.reserve_output_indices).toEqual(
      built.layout.reserveOutputIndices,
    );
  }
};

export const expectConsolidateReserveRedeemerLayout = (
  built: SDKUsers.BuiltReservePayoutTx<SDKUsers.ConsolidateReserveLayout>,
): void => {
  const tx = built.tx.toTransaction();
  const pointers = getRedeemerPointersInContextOrder(tx);
  const observer = decodeRedeemer<SDK.ReserveObserverRedeemer>(
    tx,
    pointers[Number(built.layout.reserveObserverWithdrawalRedeemerIndex)]!,
    SDK.ReserveObserverRedeemer,
  );
  expect("ConsolidateReserve" in observer).toBe(true);
  if (!("ConsolidateReserve" in observer)) return;
  expect(observer.ConsolidateReserve.hub_ref_input_index).toBe(
    built.layout.hubRefInputIndex,
  );
  expect(observer.ConsolidateReserve.reserve_output_indices).toEqual(
    built.layout.reserveOutputIndices,
  );
  for (const reserveInputIndex of built.layout.reserveInputIndices) {
    const spendCbor = findRedeemerDataCbor(tx, {
      tag: CML.RedeemerTag.Spend,
      index: reserveInputIndex,
    });
    expect(Data.from(spendCbor!)).toEqual(Data.from(Data.void()));
  }
};

export const expectRefundRedeemerLayout = (
  built: SDKUsers.BuiltReservePayoutTx<SDKUsers.SettleWithdrawalsBatchLayout>,
  validityOverride: SDK.WithdrawalValidity,
) => {
  expectSettleWithdrawalsRedeemerLayout(built);
  expect(built.layout.reserveObserverWithdrawalRedeemerIndex).toBeNull();
  if (!("SettleWithdrawals" in built.layout.action)) return;
  expect(built.layout.action.SettleWithdrawals.items).toHaveLength(1);
  expect(built.layout.action.SettleWithdrawals.items[0]!.purpose).toEqual({
    RefundInvalid: { validity: validityOverride },
  });
};
