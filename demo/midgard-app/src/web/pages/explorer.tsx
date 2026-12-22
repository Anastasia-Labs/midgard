import { More } from "../components/more.js";
import { Search } from "../components/search.js";
import { Strata } from "../components/strata.js";
import {
  Ada,
  Code,
  Empty,
  Level,
  LoadError,
  PageTitle,
  Skeleton,
  TimeAgo,
} from "../components/ui.js";
import { type ListedTransaction } from "../node-api.js";
import { useAllBlocks, useDecoded, useTransactions } from "../queries.js";

const TransactionRow = ({
  tx: { txId, tx, blockTime, headLevel },
}: {
  readonly tx: ListedTransaction;
}) => {
  const { data } = useDecoded(txId, tx);
  return (
    <li>
      <span className="row-name">
        <Code text={txId} label="Transaction" href={`/tx/${txId}`} />
        <Level level={headLevel} />
      </span>
      <span className="row-value">
        {data === undefined ? (
          <span className="pending">…</span>
        ) : (
          <Ada lovelace={data.moved} />
        )}
        <small>
          {blockTime === null ? (
            "In the next block"
          ) : (
            <TimeAgo time={Date.parse(blockTime)} />
          )}
        </small>
      </span>
    </li>
  );
};

const Transactions = () => {
  const pages = useTransactions();
  // A block can take some between two reads, which lists those again.
  const txs = pages.data && [
    ...new Map(
      pages.data.pages.flatMap((page) => page.txs).map((tx) => [tx.txId, tx]),
    ).values(),
  ];
  if (txs === undefined)
    return pages.error === null ? (
      <Skeleton lines={8} />
    ) : (
      <LoadError error={pages.error} retry={pages.refetch} />
    );
  if (txs.length === 0)
    return (
      <Empty title="No transactions yet">
        <p>They appear here about a second after somebody sends one.</p>
      </Empty>
    );
  return (
    <>
      <ul className="rows">
        {txs.map((tx) => (
          <TransactionRow key={tx.txId} tx={tx} />
        ))}
      </ul>
      <More pages={pages}>Older transactions</More>
    </>
  );
};

const Blocks = () => {
  const pages = useAllBlocks();
  const blocks = pages.data?.pages.flatMap((page) => page.blocks);
  if (blocks === undefined)
    return pages.error === null ? (
      <Skeleton lines={8} />
    ) : (
      <LoadError error={pages.error} retry={pages.refetch} />
    );
  if (blocks.length === 0)
    return (
      <Empty title="No blocks yet">
        <p>The first one appears with the first deposit.</p>
      </Empty>
    );
  return (
    <>
      <Strata blocks={blocks} />
      <More pages={pages}>Older blocks</More>
    </>
  );
};

export const ExplorerPage = () => (
  <>
    <PageTitle title="Explorer">
      <Search />
    </PageTitle>
    <div className="explorer">
      <section className="panel" aria-labelledby="blocks-title">
        <div className="panel-head">
          <h2 id="blocks-title">Blocks</h2>
          <span className="fine">Newest first</span>
        </div>
        <Blocks />
      </section>
      <section className="panel" aria-labelledby="transactions-title">
        <div className="panel-head">
          <h2 id="transactions-title">Transactions</h2>
          <span className="fine">Newest first</span>
        </div>
        <Transactions />
      </section>
    </div>
  </>
);
