import { useInfiniteQuery } from "@tanstack/react-query";

import { type DecodedTransaction } from "../chain/decode.js";
import {
  Ada,
  Code,
  Empty,
  LoadError,
  PageTitle,
  Skeleton,
} from "../components/ui.js";
import { loadChain } from "../load-chain.js";
import { nodeApi, useMidgardCoins } from "../queries.js";

type AddressTransaction = {
  readonly txHash: string;
  /** Signed by this address's key, so it spent from here. */
  readonly sent: boolean;
  readonly lovelace: bigint;
};

type AddressPageData = {
  readonly txs: readonly AddressTransaction[];
  readonly nextCursor: string | null;
} | null;

const sum = (outputs: DecodedTransaction["outputs"]): bigint =>
  outputs.reduce((total, { lovelace }) => total + lovelace, 0n);

const describe = (
  { txHash, outputs, signers }: DecodedTransaction,
  address: string,
  key: string | undefined,
): AddressTransaction => {
  const away = outputs.filter((output) => output.address !== address);
  const sent = key !== undefined && signers.includes(key) && away.length > 0;
  return {
    txHash,
    sent,
    lovelace: sent
      ? sum(away)
      : sum(outputs.filter((output) => output.address === address)),
  };
};

const readTransactions = async (
  address: string,
  cursor: string | undefined,
): Promise<AddressPageData> => {
  const page = await nodeApi.addressTransactions(address, cursor);
  if (page === undefined) return null;
  const chain = await loadChain();
  const key = chain.spendingKeyHash(address);
  return {
    txs: page.txs.map((cbor) =>
      describe(chain.decodeTransaction(cbor), address, key),
    ),
    nextCursor: page.nextCursor,
  };
};

const Transactions = ({ address }: { readonly address: string }) => {
  const query = useInfiniteQuery({
    queryKey: ["address-transactions", address],
    queryFn: ({ pageParam }) => readTransactions(address, pageParam),
    initialPageParam: undefined as string | undefined,
    getNextPageParam: (page) => page?.nextCursor ?? undefined,
    refetchInterval: ({ state }) =>
      (state.data?.pages.length ?? 0) > 1 ? false : 15_000,
  });
  if (query.data === undefined)
    return query.error === null ? (
      <Skeleton />
    ) : (
      <LoadError error={query.error} retry={query.refetch} />
    );
  if (query.data.pages[0] === null)
    return (
      <Empty title="This node keeps no history by address">
        <p>The balance above is complete.</p>
      </Empty>
    );
  const txs = query.data.pages.flatMap((page) => page?.txs ?? []);
  if (txs.length === 0)
    return (
      <Empty title="No transactions">
        <p>Deposits count toward the balance but are not listed here.</p>
      </Empty>
    );
  return (
    <>
      <ul className="rows">
        {txs.map(({ txHash, sent, lovelace }) => (
          <li key={txHash}>
            <Code text={txHash} label="Transaction" href={`/tx/${txHash}`} />
            <span className="row-value">
              <span>
                {sent ? "−" : "+"}
                <Ada lovelace={lovelace} />
              </span>
              <small>{sent ? "Sent" : "Received"}</small>
            </span>
          </li>
        ))}
      </ul>
      {query.hasNextPage ? (
        <button
          type="button"
          className="button-quiet"
          disabled={query.isFetchingNextPage}
          onClick={() => void query.fetchNextPage()}
        >
          More transactions
        </button>
      ) : null}
    </>
  );
};

export const AddressPage = ({ address }: { readonly address: string }) => {
  const { data, error, refetch } = useMidgardCoins(address);
  const total = data?.reduce((sum, coin) => sum + coin.lovelace, 0n);
  const withTokens = data?.filter((coin) => !coin.plain).length ?? 0;
  return (
    <>
      <PageTitle title="Address">
        <Code text={address} label="Address" full copy />
      </PageTitle>
      <section className="panel">
        <h2 className="label">Balance on Midgard</h2>
        {total === undefined ? (
          error === null ? (
            <Skeleton lines={1} />
          ) : (
            <LoadError error={error} retry={refetch} />
          )
        ) : (
          <>
            <p className="balance">
              <Ada lovelace={total} />
            </p>
            <p className="fine">
              In {data?.length ?? 0} {data?.length === 1 ? "coin" : "coins"}
              {withTokens === 0
                ? ""
                : `, ${withTokens.toString()} of them with other tokens`}
            </p>
          </>
        )}
      </section>
      <section className="panel" aria-labelledby="address-transactions">
        <div className="panel-head">
          <h2 id="address-transactions">Transactions</h2>
          <span className="fine">In order of hash, not time</span>
        </div>
        <Transactions address={address} />
      </section>
    </>
  );
};
