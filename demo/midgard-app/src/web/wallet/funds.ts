/** What the account holds, what is leaving it, and what happened to it. */
import {
  keepPreviousData,
  useQuery,
  useQueryClient,
} from "@tanstack/react-query";
import { useEffect, useMemo } from "react";

import {
  type Activity,
  activityId,
  type Listed,
  mergeActivity,
  type Observation,
} from "../activity.js";
import { failActivity, forgetActivity, readAsked, useAsked } from "../asked.js";
import {
  listTransaction,
  readDeposits,
  readTransactions,
  readWithdrawals,
} from "../history.js";
import { loadChain } from "../load-chain.js";
import { type Coin, coinId } from "../node-api.js";
import { type Progress, progressOf, SEND_LISTED_MS } from "../progress.js";
import { nodeApi, useMidgardCoins, useNow, useTiming } from "../queries.js";

export type Funds = {
  readonly total: bigint;
  /** On its way to Cardano: still counted, no longer to be spent. */
  readonly leaving: bigint;
  /** The rest, without what lies in coins that also hold tokens. */
  readonly spendable: bigint;
  readonly coins: readonly Coin[];
  /** Coins on their way to Cardano, as `txHash#index`. */
  readonly reserved: ReadonlySet<string>;
};

const NONE: readonly Listed[] = [];
/** The most the node answers for in one status request. */
const MAX_STATUSES = 100;

/** What the network lists for the account, the newest of each kind. */
const useListed = (address: string | null) =>
  useQuery({
    queryKey: ["history", address],
    queryFn: async () =>
      (
        await Promise.all([
          readTransactions(address!),
          readDeposits(address!),
          readWithdrawals(address!),
        ])
      ).flatMap(({ rows }) => rows),
    enabled: address !== null,
    refetchInterval: 10_000,
  });

/**
 * Payments that made a coin here and are in no block yet: the address lists
 * have only what a block holds.
 */
const useArriving = (
  address: string | null,
  listed: readonly Listed[] | undefined,
): readonly Listed[] => {
  const coins = useMidgardCoins(address).data;
  const unlisted = useMemo(() => {
    if (listed === undefined || coins === undefined) return [];
    const known = new Set(listed.map(({ item }) => activityId(item)));
    return [...new Set(coins.map(({ txHash }) => txHash))]
      .filter((txHash) => !known.has(txHash))
      .slice(0, MAX_STATUSES);
  }, [coins, listed]);
  const { data } = useQuery({
    queryKey: ["arriving", address, unlisted],
    queryFn: async () => {
      const accepted = (await nodeApi.transactionStatuses(unlisted)).filter(
        ({ status }) => status === "accepted",
      );
      const records = await Promise.all(
        accepted.map(({ txId }) => nodeApi.transaction(txId)),
      );
      return Promise.all(
        records.flatMap((record) =>
          record === undefined ? [] : [listTransaction(record, address!)],
        ),
      );
    },
    enabled: unlisted.length > 0,
    placeholderData: keepPreviousData,
  });
  return unlisted.length === 0 ? NONE : (data ?? NONE);
};

/** Everything that happened to the account, newest first. */
export const useActivity = (address: string | null) => {
  const { data: listed, error, refetch } = useListed(address);
  const arriving = useArriving(address, listed);
  const asked = useAsked(address);
  const items = useMemo(() => {
    if (address === null) return [];
    const known = new Set(listed?.map(({ item }) => activityId(item)));
    return mergeActivity(address, asked, [
      ...(listed ?? NONE),
      ...arriving.filter(({ item }) => !known.has(activityId(item))),
    ]);
  }, [address, arriving, asked, listed]);
  return { items, loaded: listed !== undefined, error, refetch };
};

/** Asked to leave, and no block has decided about it yet. */
const isLeaving = (entry: Listed | { readonly item: Activity }): boolean =>
  entry.item.failed === undefined &&
  (!("observation" in entry) ||
    entry.observation.status?.status === "awaiting");

const fundsOf = (
  coins: readonly Coin[],
  items: ReturnType<typeof mergeActivity>,
): Funds => {
  const reserved = new Set(
    items.flatMap((entry) =>
      "coin" in entry.item && isLeaving(entry) ? [entry.item.coin] : [],
    ),
  );
  let total = 0n;
  let leaving = 0n;
  let spendable = 0n;
  for (const coin of coins) {
    total += coin.lovelace;
    if (reserved.has(coinId(coin))) leaving += coin.lovelace;
    else if (coin.plain) spendable += coin.lovelace;
  }
  return { total, leaving, spendable, coins, reserved };
};

/** The funds, to show. */
export const useFunds = (address: string | null) => {
  const query = useMidgardCoins(address);
  const { items } = useActivity(address);
  const data = useMemo(
    () => (query.data === undefined ? undefined : fundsOf(query.data, items)),
    [items, query.data],
  );
  return { ...query, data };
};

/**
 * The funds, to spend. Read anew: a page that has not read what another device
 * asked for would spend a coin that is leaving, and so undo that move.
 */
export const readFunds = async (address: string): Promise<Funds> => {
  const chain = await loadChain();
  const [coins, { rows }] = await Promise.all([
    chain.coinsOf(await chain.midgardProvider(), address),
    readWithdrawals(address),
  ]);
  return fundsOf(coins, mergeActivity(address, readAsked(address), rows));
};

const FAST_MS = 1_000;
const SLOW_MS = 15_000;
/** Written to Cardano: only days change it now. */
const IDLE_MS = 60_000;

/**
 * An event the node has not heard of may be lost, or the node may be behind
 * Cardano. Only a node that keeps up can tell, so any other is asked again.
 */
const knownMissing = async <T>(
  { expiresAt = Infinity }: { readonly expiresAt?: number },
  status: T | undefined,
): Promise<T | undefined> => {
  if (
    status === undefined &&
    Date.now() > expiresAt &&
    !(await nodeApi.readiness()).ready
  )
    throw new Error("the node is behind Cardano");
  return status;
};

const observe = async (item: Activity): Promise<Observation> => {
  switch (item.kind) {
    case "deposit":
      return {
        kind: "deposit",
        status: await knownMissing(
          item,
          await nodeApi.deposit({ eventId: item.eventId }),
        ),
      };
    case "withdrawal":
      return {
        kind: "withdrawal",
        status: await knownMissing(
          item,
          await nodeApi.withdrawal({ eventId: item.eventId }),
        ),
      };
    case "send":
    case "receipt":
    case "prepared-withdrawal": {
      const [status] = await nodeApi.transactionStatuses([item.txHash]);
      return { kind: "transaction", status };
    }
  }
};

const pollEvery = (
  item: Activity,
  observation: Observation | undefined,
): number => {
  if (observation?.kind !== "transaction") return SLOW_MS;
  switch (observation.status?.status) {
    case undefined:
    case "not_found":
      return Date.now() - item.at < SEND_LISTED_MS ? FAST_MS : SLOW_MS;
    case "committed":
      return IDLE_MS;
    case "accepted":
    case "rejected":
      return SLOW_MS;
  }
};

/** The block that holds it is too deep in Cardano to be undone. */
const isSafe = ({ status }: Observation): boolean =>
  status?.headLevel === "safe" ||
  status?.headLevel === "merged" ||
  status?.headLevel === "final";

/**
 * How far something got that the network's lists do not show. When it is safe
 * it has left their newest entries, so this device forgets it too.
 */
export const useProgress = (address: string, item: Activity): Progress => {
  const now = useNow();
  const queries = useQueryClient();
  const { data } = useQuery({
    queryKey: ["progress", activityId(item)],
    queryFn: () => observe(item),
    enabled: item.failed === undefined,
    refetchInterval: ({ state }) => pollEvery(item, state.data),
  });
  const progress = progressOf(item, data, now, useTiming());
  const { outcome, headline } = progress;
  const safe = data !== undefined && isSafe(data);
  // The public node hears of a payment a moment after the operator took it.
  // Coins read before that still show the old balance.
  const accepted =
    data?.kind === "transaction" && data.status?.status === "accepted";
  useEffect(() => {
    if (accepted) void queries.invalidateQueries({ queryKey: ["coins"] });
  }, [accepted, queries]);
  useEffect(() => {
    if (item.failed !== undefined) return;
    if (outcome === "failed") failActivity(address, activityId(item), headline);
    else if (safe && item.kind !== "prepared-withdrawal")
      forgetActivity(address, activityId(item));
  }, [address, headline, item, outcome, safe]);
  return progress;
};
