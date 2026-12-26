/** What the page keeps asking the network, and how often. */
import { QueryCache, QueryClient, useQuery } from "@tanstack/react-query";
import { useEffect, useState } from "react";

import { readStatus } from "./app-api.js";
import { config } from "./config.js";
import { createNodeApi } from "./node-api.js";

const nodeApi = createNodeApi(config.nodeUrl);

export const queryClient = new QueryClient({
  // The page says it in plain words; the console keeps the cause.
  queryCache: new QueryCache({ onError: (error) => console.error(error) }),
  defaultOptions: { queries: { retry: 1, staleTime: 5_000 } },
});

const NEW_BLOCKS_MS = 8_000;
/** A send is accepted in about a second, so it should show about as fast. */
const NEW_TRANSACTIONS_MS = 2_000;

/** The time, moving, so ages and countdowns stay true. */
export const useNow = (everyMs = 5_000): number => {
  const [now, setNow] = useState(Date.now);
  useEffect(() => {
    const timer = setInterval(() => setNow(Date.now()), everyMs);
    return () => clearInterval(timer);
  }, [everyMs]);
  return now;
};

/** What the deployment fixes; undefined until the node answered. */
export const useProtocol = () =>
  useQuery({
    queryKey: ["protocol"],
    queryFn: nodeApi.protocol,
    staleTime: Infinity,
  }).data;

export const useLatestBlocks = () =>
  useQuery({
    queryKey: ["blocks", "latest"],
    queryFn: nodeApi.blocks,
    refetchInterval: NEW_BLOCKS_MS,
  });

export const useLatestTransactions = () =>
  useQuery({
    queryKey: ["transactions", "latest"],
    queryFn: nodeApi.transactions,
    refetchInterval: NEW_TRANSACTIONS_MS,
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
    queryFn: readStatus,
    refetchInterval: 30_000,
  });
