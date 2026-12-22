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
import { type BlockSummary, createNodeApi } from "./node-api.js";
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

export const useLatestBlocks = () =>
  useQuery({
    queryKey: ["blocks", "latest"],
    queryFn: () => nodeApi.blocks(25),
    refetchInterval: NEW_BLOCKS_MS,
  });

export const useAllBlocks = () =>
  useInfiniteQuery({
    queryKey: ["blocks", "all"],
    queryFn: ({ pageParam }) => nodeApi.blocks(25, pageParam),
    initialPageParam: undefined as string | undefined,
    getNextPageParam: ({ nextCursor }) => nextCursor ?? undefined,
    refetchInterval: ({ state }) =>
      // Older pages do not change, so only the first keeps itself fresh.
      (state.data?.pages.length ?? 0) > 1 ? false : NEW_BLOCKS_MS,
  });

const MAX_BLOCK_PAGES = 10;

/** One block's times and counts. The node lists them only page by page. */
export const findBlock = async (
  headerHash: string,
): Promise<BlockSummary | null> => {
  let cursor: string | undefined;
  for (let page = 0; page < MAX_BLOCK_PAGES; page += 1) {
    const { blocks, nextCursor } = await nodeApi.blocks(100, cursor);
    const block = blocks.find((entry) => entry.headerHash === headerHash);
    if (block !== undefined) return block;
    if (nextCursor === null) return null;
    cursor = nextCursor;
  }
  return null;
};

export const useBlock = (headerHash: string | null | undefined) =>
  useQuery({
    queryKey: ["blocks", "one", headerHash],
    queryFn: () => findBlock(headerHash!),
    enabled: typeof headerHash === "string",
    refetchInterval: ({ state }) =>
      state.data?.headLevel === "final" ? false : 30_000,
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
