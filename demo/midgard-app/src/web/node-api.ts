/** The public Midgard node's read API, as this page uses it. */
import { UserError } from "./user-error.js";

/** How far a block is on its way from accepted to irreversible. */
export type HeadLevel = "soft" | "landed" | "safe" | "merged" | "final";

export type BlockSummary = {
  readonly headerHash: string;
  readonly blockStartTime: string;
  readonly blockEndTime: string;
  readonly l2TransactionCount: number;
  readonly depositCount: number;
  readonly withdrawalCount: number;
  readonly forcedTransactionCount: number;
  readonly totalEventCount: number;
  readonly headLevel: HeadLevel;
};

export type BlockPage = {
  readonly blocks: readonly BlockSummary[];
  readonly nextCursor: string | null;
};

export type BlockTransactions = {
  readonly hashes: readonly string[];
  readonly nextCursor: string | null;
  readonly headLevel?: HeadLevel;
};

export type TransactionRecord =
  | {
      readonly kind: "found";
      /** Canonical transaction bytes, hex. */
      readonly tx: string;
      readonly headerHash: string | null;
      readonly headLevel: HeadLevel;
    }
  /** Final, so the node kept only where it is. */
  | {
      readonly kind: "pruned";
      readonly headerHash: string;
      readonly headLevel: HeadLevel;
    };

export type TransactionStatus = {
  readonly txId: string;
  readonly status: "accepted" | "committed" | "rejected" | "not_found";
  readonly headerHash?: string;
  readonly headLevel?: HeadLevel;
  readonly reasonCode?: string;
};

export type DepositStatus = {
  readonly eventId: string;
  readonly status: "awaiting" | "projected" | "consumed";
  readonly inclusionTime: string | null;
  readonly cardanoTxHash: string | null;
  readonly projectedHeaderHash: string | null;
  readonly headLevel?: HeadLevel;
};

export type WithdrawalStatus = {
  readonly eventId: string;
  readonly status: "awaiting" | "projected" | "settled" | "refunded";
  readonly inclusionTime: string | null;
  readonly cardanoTxHash: string | null;
  readonly headerHash: string | null;
  readonly headLevel?: HeadLevel;
  readonly validity: string | null;
};

export type Readiness = {
  readonly ready: boolean;
  readonly reasons: readonly string[];
  /** How long ago the block producer was last heard; null when it never was,
   * undefined when this node does not listen for it. */
  readonly producerSilentMs: number | null | undefined;
};

/** An unspent output on Midgard. */
export type Coin = {
  readonly txHash: string;
  readonly outputIndex: number;
  readonly lovelace: bigint;
  /** Holds ada and nothing else. */
  readonly plain: boolean;
};

export const coinId = ({
  txHash,
  outputIndex,
}: Pick<Coin, "txHash" | "outputIndex">): string =>
  `${txHash}#${outputIndex.toString()}`;

type Answer = { readonly status: number; readonly body: unknown };

const TIMEOUT_MS = 15_000;
const UNREACHABLE =
  "Midgard could not be reached. Check your connection; we will keep trying.";

export type NodeApi = ReturnType<typeof createNodeApi>;

export const createNodeApi = (nodeUrl: string) => {
  const request = async (
    path: string,
    params: Readonly<Record<string, string | undefined>> = {},
    body?: unknown,
  ): Promise<Answer> => {
    const url = new URL(`${nodeUrl}${path}`);
    for (const [name, value] of Object.entries(params))
      if (value !== undefined) url.searchParams.set(name, value);
    try {
      const response = await fetch(url, {
        signal: AbortSignal.timeout(TIMEOUT_MS),
        ...(body === undefined
          ? {}
          : {
              method: "POST",
              headers: { "Content-Type": "application/json" },
              body: JSON.stringify(body),
            }),
      });
      return { status: response.status, body: await response.json() };
    } catch {
      throw new UserError(UNREACHABLE);
    }
  };

  const failure = ({ status }: Answer): UserError =>
    new UserError(
      status === 429
        ? "Too many requests from your network. Please wait a moment."
        : "Midgard could not answer that right now. Please try again in a moment.",
    );

  /** The body of a 200, or undefined for a 404. */
  const find = async <T>(
    path: string,
    params: Readonly<Record<string, string | undefined>>,
  ): Promise<T | undefined> => {
    const answer = await request(path, params);
    if (answer.status === 404) return undefined;
    if (answer.status !== 200) throw failure(answer);
    return answer.body as T;
  };

  const read = async <T>(
    path: string,
    params: Readonly<Record<string, string | undefined>> = {},
  ): Promise<T> => {
    const found = await find<T>(path, params);
    if (found === undefined) throw failure({ status: 404, body: undefined });
    return found;
  };

  return {
    readiness: async (): Promise<Readiness> => {
      const { status, body } = await request("/readyz");
      const { reasons, softHead } = body as {
        readonly reasons?: readonly string[];
        readonly softHead?: { readonly headAgeMs: number | null };
      };
      return {
        ready: status === 200,
        reasons: reasons ?? [],
        producerSilentMs: softHead?.headAgeMs,
      };
    },

    blocks: (limit: number, cursor?: string): Promise<BlockPage> =>
      read("/blocks", { limit: limit.toString(), cursor }),

    blockTransactions: (
      headerHash: string,
      cursor?: string,
    ): Promise<BlockTransactions | undefined> =>
      find("/block", { header_hash: headerHash, limit: "50", cursor }),

    transaction: async (
      txHash: string,
    ): Promise<TransactionRecord | undefined> => {
      const answer = await request("/tx", { tx_hash: txHash });
      const body = answer.body as {
        readonly tx: string;
        readonly headerHash: string;
        readonly headLevel: HeadLevel;
      };
      switch (answer.status) {
        case 200:
          return { kind: "found", ...body };
        case 410:
          return { kind: "pruned", ...body };
        case 404:
          return undefined;
        default:
          throw failure(answer);
      }
    },

    transactionStatuses: async (
      txHashes: readonly string[],
    ): Promise<readonly TransactionStatus[]> => {
      const answer = await request("/tx-status", {}, { txHashes });
      if (answer.status !== 200) throw failure(answer);
      return (answer.body as { results: readonly TransactionStatus[] }).results;
    },

    /** Transactions touching an address, ordered by hash; undefined when the
     * node keeps no such index. */
    addressTransactions: async (
      address: string,
      cursor?: string,
    ): Promise<
      | { readonly txs: readonly string[]; readonly nextCursor: string | null }
      | undefined
    > => {
      const answer = await request("/txs", { address, limit: "20", cursor });
      if (answer.status === 501) return undefined;
      if (answer.status !== 200) throw failure(answer);
      return answer.body as {
        readonly txs: readonly string[];
        readonly nextCursor: string | null;
      };
    },

    deposit: (
      by: { readonly eventId: string } | { readonly cardanoTxHash: string },
    ): Promise<DepositStatus | undefined> => find("/deposit-status", by),

    withdrawal: (
      by: { readonly eventId: string } | { readonly cardanoTxHash: string },
    ): Promise<WithdrawalStatus | undefined> => find("/withdrawal-status", by),
  };
};
