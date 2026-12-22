/** The public Midgard node's read API, as this page uses it. */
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

/** A block with one page of its transactions. */
export type Block = BlockSummary & {
  readonly hashes: readonly string[];
  readonly nextCursor: string | null;
};

/** The block that holds something; nulls while none does. */
type Place = {
  readonly headerHash: string | null;
  readonly blockTime: string | null;
};

export type TransactionRecord = Place & {
  /** Canonical transaction bytes, hex. */
  readonly tx: string;
  readonly headLevel: HeadLevel;
};

export type ListedTransaction = TransactionRecord & { readonly txId: string };

export type TransactionStatus = {
  readonly status: "accepted" | "committed" | "rejected" | "not_found";
  readonly headLevel?: HeadLevel;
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

type ListedMove = Place & {
  readonly eventId: string;
  /** Null for an old one, whose Cardano details the node let go. */
  readonly inclusionTime: string | null;
  readonly cardanoTxHash: string | null;
  readonly headLevel: HeadLevel | null;
};

export type ListedDeposit = ListedMove & {
  readonly status: DepositStatus["status"];
  /** Amounts by unit; null when it can never be credited. */
  readonly assets: Readonly<Record<string, string>> | null;
};

export type ListedWithdrawal = ListedMove & {
  readonly status: WithdrawalStatus["status"];
  readonly validity: string | null;
  readonly assets: Readonly<Record<string, string>>;
  /** The Midgard coin it moves, as `txHash#index`. */
  readonly l2OutRef: string;
};

/** The deployment's own waits. */
export type Timing = {
  /** How long a block can be challenged before it is final. */
  readonly blockMaturityMs: number;
  /** The least time a deposit or withdrawal waits before a block takes it. */
  readonly eventWaitMs: number;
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
        : status === 400
          ? "Midgard cannot read that. Check that the address or hash is whole."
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

    timing: async (): Promise<Timing> =>
      (await read<{ readonly timing: Timing }>("/protocol-info")).timing,

    blocks: (
      cursor?: string,
    ): Promise<{
      readonly blocks: readonly BlockSummary[];
      readonly nextCursor: string | null;
    }> => read("/blocks", { limit: "25", cursor }),

    block: (headerHash: string, cursor?: string): Promise<Block | undefined> =>
      find("/block", { header_hash: headerHash, limit: "50", cursor }),

    transaction: (txHash: string): Promise<TransactionRecord | undefined> =>
      find("/tx", { tx_hash: txHash }),

    /** The latest transactions, or one address's; newest first. */
    transactions: ({
      limit = 25,
      ...where
    }: {
      readonly address?: string;
      readonly cursor?: string;
      readonly limit?: number;
    }): Promise<{
      readonly txs: readonly ListedTransaction[];
      readonly nextCursor: string | null;
    }> => read("/txs", { ...where, limit: limit.toString() }),

    deposits: (
      address: string,
      cursor?: string,
    ): Promise<{
      readonly deposits: readonly ListedDeposit[];
      readonly nextCursor: string | null;
    }> => read("/deposits", { address, limit: "25", cursor }),

    withdrawals: (
      address: string,
      cursor?: string,
    ): Promise<{
      readonly withdrawals: readonly ListedWithdrawal[];
      readonly nextCursor: string | null;
    }> => read("/withdrawals", { address, limit: "25", cursor }),

    transactionStatuses: async (
      txHashes: readonly string[],
    ): Promise<readonly (TransactionStatus & { readonly txId: string })[]> => {
      const answer = await request("/tx-status", {}, { txHashes });
      if (answer.status !== 200) throw failure(answer);
      return (
        answer.body as {
          results: readonly (TransactionStatus & { readonly txId: string })[];
        }
      ).results;
    },

    deposit: (
      by: { readonly eventId: string } | { readonly cardanoTxHash: string },
    ): Promise<DepositStatus | undefined> => find("/deposit-status", by),

    withdrawal: (
      by: { readonly eventId: string } | { readonly cardanoTxHash: string },
    ): Promise<WithdrawalStatus | undefined> => find("/withdrawal-status", by),
  };
};
