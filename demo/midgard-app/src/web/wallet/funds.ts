/** What the account holds, what is leaving it, and what just arrived. */
import { useQueries, useQuery } from "@tanstack/react-query";
import { useEffect, useMemo } from "react";

import {
  type Activity,
  activityId,
  type Observation,
  recordActivity,
  settleActivity,
  useActivity,
} from "../activity.js";
import { config } from "../config.js";
import { loadChain } from "../load-chain.js";
import { type Coin, coinId } from "../node-api.js";
import { type Progress, progressOf, SEND_LISTED_MS } from "../progress.js";
import { findBlock, nodeApi, useMidgardCoins, useNow } from "../queries.js";

export type Funds = {
  readonly total: bigint;
  /** On its way to Cardano: still counted, no longer to be spent. */
  readonly leaving: bigint;
  readonly spendable: bigint;
  readonly coins: readonly Coin[];
  /** Coins on their way to Cardano, as `txHash#index`. */
  readonly reserved: ReadonlySet<string>;
};

const reservedCoins = (activity: readonly Activity[]): ReadonlySet<string> =>
  new Set(
    activity.flatMap((item) =>
      "coin" in item && item.settled === undefined ? [item.coin] : [],
    ),
  );

export const useFunds = (address: string | null) => {
  const query = useMidgardCoins(address);
  const activity = useActivity(address);
  const funds = useMemo((): Funds | undefined => {
    if (query.data === undefined) return undefined;
    const reserved = reservedCoins(activity);
    let total = 0n;
    let leaving = 0n;
    for (const coin of query.data) {
      total += coin.lovelace;
      if (reserved.has(coinId(coin))) leaving += coin.lovelace;
    }
    return {
      total,
      leaving,
      spendable: total - leaving,
      coins: query.data,
      reserved,
    };
  }, [activity, query.data]);
  return { ...query, data: funds };
};

/** The payment that made a coin, unless this account made it itself. */
const readReceipt = async (
  address: string,
  txHash: string,
): Promise<Activity | undefined> => {
  const record = await nodeApi.transaction(txHash);
  // A deposit's coin has no transaction, and a final one lost its details.
  if (record?.kind !== "found") return undefined;
  const [chain, block] = await Promise.all([
    loadChain(),
    record.headerHash === null ? null : findBlock(record.headerHash),
  ]);
  const tx = chain.decodeTransaction(record.tx);
  const own = chain.readRecipient(address).ownerHash;
  if (tx.signers.includes(own)) return undefined;
  const lovelace = tx.outputs
    .filter((output) => output.address === address)
    .reduce((sum, output) => sum + output.lovelace, 0n);
  return {
    kind: "receipt",
    at: block === null ? Date.now() : Date.parse(block.blockEndTime),
    lovelace: lovelace.toString(),
    txHash,
  };
};

/** Turns coins from others into activity, once each. */
export const useReceipts = (
  address: string | null,
  coins: readonly Coin[] | undefined,
): void => {
  const activity = useActivity(address);
  const unknown = useMemo(() => {
    const known = new Set(activity.map(activityId));
    return [...new Set(coins?.map(({ txHash }) => txHash))]
      .filter((txHash) => !known.has(txHash))
      .slice(0, 10);
  }, [activity, coins]);
  const found = useQueries({
    queries: unknown.map((txHash) => ({
      queryKey: ["receipt", address, txHash],
      queryFn: async () => (await readReceipt(address!, txHash)) ?? null,
      staleTime: Infinity,
    })),
  });
  useEffect(() => {
    if (address === null) return;
    for (const { data } of found)
      if (data !== undefined && data !== null) recordActivity(address, data);
  });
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
  { expiresAt }: { readonly expiresAt: number },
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

/** One item with its live progress; a settled one asks nothing more. */
export const useProgress = (address: string, item: Activity): Progress => {
  const now = useNow(item.settled === undefined ? 5_000 : 60_000);
  const { data } = useQuery({
    queryKey: ["progress", activityId(item)],
    queryFn: () => observe(item),
    enabled: item.settled === undefined,
    refetchInterval: ({ state }) => pollEvery(item, state.data),
  });
  const progress = progressOf(item, data, now, config.timing);
  const { outcome, headline } = progress;
  useEffect(() => {
    if (item.settled === undefined && outcome !== undefined)
      settleActivity(address, activityId(item), { outcome, headline });
  }, [address, headline, item, outcome]);
  return progress;
};
