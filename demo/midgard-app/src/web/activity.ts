/**
 * What this account did from this device, kept here because the network has no
 * list of an account's transfers: what it is, how far it got, what is next.
 */
import { useSyncExternalStore } from "react";

import {
  type DepositStatus,
  type TransactionStatus,
  type WithdrawalStatus,
} from "./node-api.js";
import { deviceStore } from "./storage.js";

type Common = {
  /** Unix milliseconds. */
  readonly at: number;
  readonly lovelace: string;
  /** Set once nothing about it can change. */
  readonly settled?: Settled;
};

export type Outcome = "done" | "failed";
export type Settled = { readonly outcome: Outcome; readonly headline: string };

type CardanoEvent = {
  readonly eventId: string;
  readonly l1TxHash: string;
  readonly inclusionTime: number;
  /** When Cardano stops accepting the transaction. */
  readonly expiresAt: number;
};

export type Send = Common & {
  readonly kind: "send";
  readonly txHash: string;
  readonly to: string;
  readonly fee: string;
};
export type Deposit = Common & CardanoEvent & { readonly kind: "deposit" };
/** Someone else's payment to this account. */
export type Receipt = Common & {
  readonly kind: "receipt";
  readonly txHash: string;
};
/** A coin of the exact amount, set aside and waiting to be asked for. */
export type PreparedWithdrawal = Common & {
  readonly kind: "prepared-withdrawal";
  readonly txHash: string;
  readonly coin: string;
};
export type Withdrawal = Common &
  CardanoEvent & {
    readonly kind: "withdrawal";
    /** The Midgard coin it moves, as `txHash#index`. */
    readonly coin: string;
    readonly l1Address: string;
  };
export type Activity =
  | Send
  | Receipt
  | Deposit
  | PreparedWithdrawal
  | Withdrawal;

export const activityId = (item: Activity): string =>
  "txHash" in item ? item.txHash : item.l1TxHash;

const MAX_ITEMS = 100;
const listeners = new Set<() => void>();
const lists = new Map<string, readonly Activity[]>();
const NONE: readonly Activity[] = [];

const read = (address: string | null): readonly Activity[] => {
  if (address === null) return NONE;
  let list = lists.get(address);
  if (list === undefined) {
    list = deviceStore.read<readonly Activity[]>(`activity:${address}`) ?? NONE;
    lists.set(address, list);
  }
  return list;
};

const write = (address: string, list: readonly Activity[]): void => {
  lists.set(address, list);
  deviceStore.write(`activity:${address}`, list);
  for (const listener of listeners) listener();
};

export const recordActivity = (address: string, item: Activity): void => {
  const list = read(address);
  if (list.some((entry) => activityId(entry) === activityId(item))) return;
  write(
    address,
    [item, ...list]
      .sort((left, right) => right.at - left.at)
      .slice(0, MAX_ITEMS),
  );
};

/** Replaces the prepared coin with the withdrawal that asked for it. */
export const replaceActivity = (
  address: string,
  id: string,
  item: Activity,
): void => {
  write(
    address,
    read(address).map((entry) => (activityId(entry) === id ? item : entry)),
  );
};

export const settleActivity = (
  address: string,
  id: string,
  settled: Settled,
): void => {
  const item = read(address).find((entry) => activityId(entry) === id);
  if (item !== undefined) replaceActivity(address, id, { ...item, settled });
};

export const useActivity = (address: string | null): readonly Activity[] =>
  useSyncExternalStore(
    (listener) => {
      listeners.add(listener);
      return () => listeners.delete(listener);
    },
    () => read(address),
  );

/** What the node says about an item; `undefined` when it has not heard of it. */
export type Observation =
  | {
      readonly kind: "transaction";
      readonly status: TransactionStatus | undefined;
    }
  | { readonly kind: "deposit"; readonly status: DepositStatus | undefined }
  | {
      readonly kind: "withdrawal";
      readonly status: WithdrawalStatus | undefined;
    };
