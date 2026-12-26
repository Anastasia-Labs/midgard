/** The public Midgard node's read API, as this site uses it. */
import { UserError } from "./user-error.js";

/** How far a block is on its way from accepted to irreversible. */
export type HeadLevel = "soft" | "landed" | "safe" | "merged" | "final";

export type BlockSummary = {
  readonly headerHash: string;
  /** When it was written to Cardano; its safety wait starts here. */
  readonly blockTime: string;
  readonly l2TransactionCount: number;
  readonly depositCount: number;
  readonly withdrawalCount: number;
  readonly forcedTransactionCount: number;
  readonly totalEventCount: number;
  readonly headLevel: HeadLevel;
};

export type ListedTransaction = {
  readonly txId: string;
  readonly headLevel: HeadLevel;
};

/** The deployment's own waits. */
export type Timing = {
  /** How long a block can be challenged before it is final. */
  readonly blockMaturityMs: number;
  /** The least time a deposit or withdrawal waits before a block takes it. */
  readonly eventWaitMs: number;
};

/** What the deployment fixes: it never changes while a page is open. */
export type Protocol = {
  readonly timing: Timing;
  /** A transaction costs `minFeeA` lovelace a byte, and `minFeeB` once. */
  readonly protocolFeeParameters: {
    readonly minFeeA: string;
    readonly minFeeB: string;
  };
};

export type Readiness = {
  readonly ready: boolean;
  readonly reasons: readonly string[];
  /** How long ago the block producer was last heard; null when it never was,
   * undefined when this node does not listen for it. */
  readonly producerSilentMs: number | null | undefined;
};

const TIMEOUT_MS = 15_000;

export const createNodeApi = (nodeUrl: string) => {
  const read = async <T>(path: string): Promise<T> => {
    let response: Response;
    let body: unknown;
    try {
      response = await fetch(`${nodeUrl}${path}`, {
        signal: AbortSignal.timeout(TIMEOUT_MS),
      });
      body = await response.json();
    } catch {
      throw new UserError(
        "Midgard could not be reached. Check your connection; we will keep trying.",
      );
    }
    if (!response.ok)
      throw new UserError(
        response.status === 429
          ? "Too many requests from your network. Please wait a moment."
          : "Midgard could not answer that right now. Please try again in a moment.",
      );
    return body as T;
  };

  return {
    readiness: async (): Promise<Readiness> => {
      const {
        status,
        reasons = [],
        softHead,
      } = await read<{
        readonly status: "ready" | "not_ready";
        readonly reasons?: readonly string[];
        readonly softHead?: { readonly headAgeMs: number | null };
      }>("/sync-status");
      return {
        ready: status === "ready",
        reasons,
        producerSilentMs: softHead?.headAgeMs,
      };
    },

    protocol: () => read<Protocol>("/protocol-info"),

    /** The latest blocks, newest first. */
    blocks: async (): Promise<readonly BlockSummary[]> =>
      (
        await read<{ readonly blocks: readonly BlockSummary[] }>(
          "/blocks?limit=25",
        )
      ).blocks,

    /** The latest transactions, newest first. */
    transactions: async (): Promise<readonly ListedTransaction[]> =>
      (
        await read<{ readonly txs: readonly ListedTransaction[] }>(
          "/txs?limit=3",
        )
      ).txs,
  };
};
