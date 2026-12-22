/**
 * What happened to an account's funds. The network's own lists say most of it;
 * this device adds what it asked for until those lists have it.
 */
import {
  type DepositStatus,
  type TransactionStatus,
  type WithdrawalStatus,
} from "./node-api.js";

type Common = {
  /** Unix milliseconds. */
  readonly at: number;
  readonly lovelace: string;
  /** Tokens moved with it. */
  readonly tokens?: boolean;
  /** Why it came to nothing, kept because the network forgets a refusal. */
  readonly failed?: string;
};

export type CardanoEvent = {
  readonly eventId: string;
  /** Null for an old one, whose Cardano details the node let go. */
  readonly l1TxHash: string | null;
  readonly inclusionTime: number;
  /** When Cardano stops accepting it; absent once Cardano has it. */
  readonly expiresAt?: number;
};

export type Send = Common & {
  readonly kind: "send";
  readonly txHash: string;
  /** The account itself, for a payment that only rearranged its coins. */
  readonly to: string;
  readonly fee: string;
};
/** Someone else's payment to this account. */
export type Receipt = Common & {
  readonly kind: "receipt";
  readonly txHash: string;
  /** To a program, which can have spent some of it from here itself. */
  readonly unsure?: boolean;
};
export type Deposit = Common & CardanoEvent & { readonly kind: "deposit" };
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
  };
export type Activity =
  | Send
  | Receipt
  | Deposit
  | PreparedWithdrawal
  | Withdrawal;

export const activityId = (item: Activity): string =>
  "txHash" in item ? item.txHash : item.eventId;

type BlockTime = {
  /** When its block was written to Cardano. */
  readonly blockTime?: string | null;
};

/** What the node says about an item; `undefined` when it has not heard of it. */
export type Observation =
  | {
      readonly kind: "transaction";
      readonly status: (TransactionStatus & BlockTime) | undefined;
    }
  | {
      readonly kind: "deposit";
      readonly status:
        | (Pick<DepositStatus, "status" | "headLevel"> & BlockTime)
        | undefined;
    }
  | {
      readonly kind: "withdrawal";
      readonly status:
        | (Pick<WithdrawalStatus, "status" | "headLevel" | "validity"> &
            BlockTime)
        | undefined;
    };

/** An item as the network lists it, with how far it got. */
export type Listed = {
  readonly item: Activity;
  readonly observation: Observation;
};

/**
 * One account's activity, newest first: the network's lists, and what this
 * device asked for that they do not have yet. An amount set aside stays what
 * it is here until its withdrawal is asked for, and is then part of that,
 * unless that came to nothing.
 */
export const mergeActivity = (
  address: string,
  asked: readonly Activity[],
  listed: readonly Listed[],
): readonly (Listed | { readonly item: Activity })[] => {
  const moves = [...asked, ...listed.map(({ item }) => item)].filter(
    (item) => "coin" in item,
  );
  const setAside = new Set(moves.map(({ coin }) => coin.split("#")[0]));
  const withdrawn = new Set(
    moves
      .filter(({ kind, failed }) => kind === "withdrawal" && !failed)
      .map(({ coin }) => coin),
  );
  const askedAt = new Map(asked.map((item) => [activityId(item), item.at]));
  const known = listed
    .filter(
      ({ item }) =>
        !(
          item.kind === "send" &&
          item.to === address &&
          setAside.has(item.txHash)
        ),
    )
    .map(({ item, observation }) => ({
      item: { ...item, at: askedAt.get(activityId(item)) ?? item.at },
      observation,
    }));
  const knownIds = new Set(known.map(({ item }) => activityId(item)));
  return [
    ...asked
      .filter(
        (item) =>
          !knownIds.has(activityId(item)) &&
          !(item.kind === "prepared-withdrawal" && withdrawn.has(item.coin)),
      )
      .map((item) => ({ item })),
    ...known,
  ].sort((left, right) => right.item.at - left.item.at);
};
