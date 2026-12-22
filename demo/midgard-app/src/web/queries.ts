/** What the page keeps asking the network, and how often. */
import {
  QueryCache,
  QueryClient,
  useInfiniteQuery,
  useQuery,
} from "@tanstack/react-query";
import { useEffect, useState } from "react";

import { appApi } from "./app-api.js";
import { config } from "./config.js";
import { loadChain } from "./load-chain.js";
import { createNodeApi } from "./node-api.js";
import { type ConnectedWallet } from "./session.js";

export const nodeApi = createNodeApi(config.nodeUrl);

export const queryClient = new QueryClient({
  // The page says it in plain words; the console keeps the cause.
  queryCache: new QueryCache({ onError: (error) => console.error(error) }),
  defaultOptions: { queries: { retry: 1, staleTime: 5_000 } },
});

const NEW_BLOCKS_MS = 8_000;

/** The time, moving, so ages and countdowns stay true. */
export const useNow = (everyMs = 5_000): number => {
  const [now, setNow] = useState(Date.now);
  useEffect(() => {
    const timer = setInterval(() => setNow(Date.now()), everyMs);
    return () => clearInterval(timer);
  }, [everyMs]);
  return now;
};

const timingQuery = {
  queryKey: ["timing"],
  queryFn: nodeApi.timing,
  staleTime: Infinity,
};

export const readTiming = () => queryClient.ensureQueryData(timingQuery);

/** The deployment's waits; undefined until the node answered. */
export const useTiming = () => useQuery(timingQuery).data;

export const useLatestBlocks = () =>
  useQuery({
    queryKey: ["blocks", "latest"],
    queryFn: () => nodeApi.blocks(),
    refetchInterval: NEW_BLOCKS_MS,
  });

/**
 * A list that grows into the past. All its pages stay fresh, at one request
 * per interval: the longer the list, the longer until it is read again.
 */
export const usePages = <T extends { readonly nextCursor: string | null }>(
  queryKey: readonly unknown[],
  readPage: (cursor?: string) => Promise<T>,
  freshMs = NEW_BLOCKS_MS,
) =>
  useInfiniteQuery({
    queryKey,
    queryFn: ({ pageParam }) => readPage(pageParam),
    initialPageParam: undefined as string | undefined,
    getNextPageParam: ({ nextCursor }) => nextCursor ?? undefined,
    refetchInterval: ({ state }) => freshMs * (state.data?.pages.length ?? 1),
  });

export const useAllBlocks = () =>
  usePages(["blocks", "all"], (cursor) => nodeApi.blocks(cursor));

export const useLatestTransactions = (limit: number) =>
  useQuery({
    queryKey: ["transactions", "latest"],
    queryFn: () => nodeApi.transactions({ limit }),
    refetchInterval: NEW_BLOCKS_MS,
  });

/** Every transaction, newest first, those no block holds yet included. */
export const useTransactions = () =>
  usePages(["transactions", "all"], (cursor) =>
    nodeApi.transactions({ cursor }),
  );

/** A transaction's bytes, read. The library that reads them comes on first use. */
export const useDecoded = (txHash: string, tx: string) =>
  useQuery({
    queryKey: ["decoded", txHash],
    queryFn: async () => (await loadChain()).decodeTransaction(tx),
    staleTime: Infinity,
  });

export const useReadiness = () =>
  useQuery({
    queryKey: ["readiness"],
    queryFn: nodeApi.readiness,
    refetchInterval: 15_000,
  });

export const useCardanoStatus = () =>
  useQuery({
    queryKey: ["cardano-status"],
    queryFn: appApi.status,
    refetchInterval: 30_000,
  });

export const useMidgardCoins = (address: string | null) =>
  useQuery({
    queryKey: ["coins", address],
    queryFn: async () => {
      const chain = await loadChain();
      return chain.coinsOf(await chain.midgardProvider(), address!);
    },
    enabled: address !== null,
    refetchInterval: 10_000,
  });

export const useCardanoBalance = (wallet: ConnectedWallet | null) =>
  useQuery({
    queryKey: ["cardano-balance", wallet?.stakeAddress],
    queryFn: async () => {
      const chain = await loadChain();
      return chain.cardanoBalance(await wallet!.api.getBalance());
    },
    enabled: wallet !== null,
    refetchInterval: 20_000,
  });
