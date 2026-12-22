/** The network's lists of what an address did, told from its owner's side. */
import { type Activity, type Listed } from "./activity.js";
import { type DecodedTransaction } from "./chain/decode.js";
import { loadChain } from "./load-chain.js";
import {
  type HeadLevel,
  type ListedDeposit,
  type ListedWithdrawal,
  type TransactionRecord,
} from "./node-api.js";
import { nodeApi, readTiming } from "./queries.js";

export type HistoryPage = {
  readonly rows: readonly Listed[];
  readonly nextCursor: string | null;
};

const hasTokens = (outputs: DecodedTransaction["outputs"]): boolean =>
  outputs.some(({ tokens }) => tokens.length > 0);

const sum = (outputs: DecodedTransaction["outputs"]): bigint =>
  outputs.reduce((total, { lovelace }) => total + lovelace, 0n);

/** `key` spends from the address; undefined for a program's. */
const readPayment = (
  { txHash, outputs, signers, fee }: DecodedTransaction,
  address: string,
  key: string | undefined,
  at: number,
): Activity => {
  const kept = outputs.filter((output) => output.address === address);
  const away = outputs.filter((output) => output.address !== address);
  const spent = key === undefined ? kept.length === 0 : signers.includes(key);
  if (!spent)
    return {
      kind: "receipt",
      at,
      lovelace: sum(kept).toString(),
      tokens: hasTokens(kept),
      txHash,
      unsure: key === undefined,
    };
  return {
    kind: "send",
    at,
    lovelace: (away.length === 0
      ? (kept[0]?.lovelace ?? 0n)
      : sum(away)
    ).toString(),
    tokens: hasTokens(away),
    txHash,
    to: away[0]?.address ?? address,
    fee: fee.toString(),
  };
};

/** A transaction an address was part of. */
export const listTransaction = async (
  { tx, headLevel, blockTime }: TransactionRecord,
  address: string,
): Promise<Listed> => {
  const chain = await loadChain();
  const item = readPayment(
    chain.decodeTransaction(tx),
    address,
    chain.spendingKeyHash(address),
    blockTime === null ? Date.now() : Date.parse(blockTime),
  );
  return {
    item,
    observation: {
      kind: "transaction",
      status: {
        status: blockTime === null ? "accepted" : "committed",
        headLevel,
        blockTime,
      },
    },
  };
};

export const readTransactions = async (
  address: string,
  cursor?: string,
): Promise<HistoryPage> => {
  const { txs, nextCursor } = await nodeApi.transactions({ address, cursor });
  return {
    rows: await Promise.all(txs.map((tx) => listTransaction(tx, address))),
    nextCursor,
  };
};

/** What a deposit and a withdrawal share. */
const readMove = (
  move: ListedDeposit | ListedWithdrawal,
  eventWaitMs: number,
) => {
  const blockTime = move.blockTime === null ? 0 : Date.parse(move.blockTime);
  const inclusionTime =
    move.inclusionTime === null ? blockTime : Date.parse(move.inclusionTime);
  return {
    event: {
      // Cardano took it about this long before a block could.
      at: inclusionTime - eventWaitMs,
      lovelace: move.assets?.lovelace ?? "0",
      tokens: Object.keys(move.assets ?? {}).some(
        (unit) => unit !== "lovelace",
      ),
      eventId: move.eventId,
      l1TxHash: move.cardanoTxHash,
      inclusionTime,
    },
    place: {
      headLevel: move.headLevel ?? (undefined as HeadLevel | undefined),
      blockTime: move.blockTime,
    },
  };
};

export const readDeposits = async (
  address: string,
  cursor?: string,
): Promise<HistoryPage> => {
  const [{ deposits, nextCursor }, { eventWaitMs }] = await Promise.all([
    nodeApi.deposits(address, cursor),
    readTiming(),
  ]);
  return {
    rows: deposits.map((deposit) => {
      const { event, place } = readMove(deposit, eventWaitMs);
      return {
        item: {
          ...event,
          kind: "deposit",
          failed:
            deposit.assets === null
              ? "Cannot be credited on Midgard"
              : undefined,
        },
        observation: {
          kind: "deposit",
          status: { ...place, status: deposit.status },
        },
      };
    }),
    nextCursor,
  };
};

export const readWithdrawals = async (
  address: string,
  cursor?: string,
): Promise<HistoryPage> => {
  const [{ withdrawals, nextCursor }, { eventWaitMs }] = await Promise.all([
    nodeApi.withdrawals(address, cursor),
    readTiming(),
  ]);
  return {
    rows: withdrawals.map((withdrawal) => {
      const { event, place } = readMove(withdrawal, eventWaitMs);
      return {
        item: { ...event, kind: "withdrawal", coin: withdrawal.l2OutRef },
        observation: {
          kind: "withdrawal",
          status: {
            ...place,
            status: withdrawal.status,
            validity: withdrawal.validity,
          },
        },
      };
    }),
    nextCursor,
  };
};
