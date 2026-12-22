import { useQuery } from "@tanstack/react-query";

import { Search } from "../components/search.js";
import { Strata } from "../components/strata.js";
import {
  Code,
  Empty,
  Level,
  LoadError,
  PageTitle,
  Skeleton,
  TimeAgo,
} from "../components/ui.js";
import { type BlockSummary } from "../node-api.js";
import { nodeApi, useAllBlocks } from "../queries.js";

const LATEST = 10;

/** The node lists transactions per block, so the newest come from its newest
 * blocks that hold any. */
const latestTransactions = async (blocks: readonly BlockSummary[]) => {
  const found: { readonly txHash: string; readonly block: BlockSummary }[] = [];
  for (const block of blocks) {
    if (block.l2TransactionCount === 0) continue;
    const page = await nodeApi.blockTransactions(block.headerHash);
    for (const txHash of page?.hashes ?? []) found.push({ txHash, block });
    if (found.length >= LATEST) break;
  }
  return found.slice(0, LATEST);
};

const LatestTransactions = ({
  blocks,
}: {
  readonly blocks: readonly BlockSummary[];
}) => {
  const newest = blocks[0]?.headerHash;
  const { data, error, refetch } = useQuery({
    queryKey: ["latest-transactions", newest],
    queryFn: () => latestTransactions(blocks),
    placeholderData: (previous) => previous,
  });
  if (data === undefined)
    return error === null ? (
      <Skeleton lines={6} />
    ) : (
      <LoadError error={error} retry={refetch} />
    );
  if (data.length === 0)
    return (
      <Empty title="No recent transactions">
        <p>They appear here as soon as a block holds one.</p>
      </Empty>
    );
  return (
    <ul className="rows">
      {data.map(({ txHash, block }) => (
        <li key={txHash}>
          <Code text={txHash} label="Transaction" href={`/tx/${txHash}`} />
          <TimeAgo time={Date.parse(block.blockEndTime)} />
          <Level level={block.headLevel} />
        </li>
      ))}
    </ul>
  );
};

export const ExplorerPage = () => {
  const {
    data,
    error,
    refetch,
    hasNextPage,
    fetchNextPage,
    isFetchingNextPage,
  } = useAllBlocks();
  const blocks = data?.pages.flatMap((page) => page.blocks);
  return (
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
          {blocks === undefined ? (
            error === null ? (
              <Skeleton lines={8} />
            ) : (
              <LoadError error={error} retry={refetch} />
            )
          ) : blocks.length === 0 ? (
            <Empty title="No blocks yet">
              <p>The first one appears with the first deposit.</p>
            </Empty>
          ) : (
            <Strata blocks={blocks} />
          )}
          {hasNextPage ? (
            <button
              type="button"
              className="button-quiet"
              disabled={isFetchingNextPage}
              onClick={() => void fetchNextPage()}
            >
              {isFetchingNextPage ? "Loading older blocks" : "Older blocks"}
            </button>
          ) : null}
        </section>
        <section className="panel" aria-labelledby="transactions-title">
          <div className="panel-head">
            <h2 id="transactions-title">Transactions</h2>
            <span className="fine">Newest first</span>
          </div>
          {blocks === undefined ? (
            error === null ? (
              <Skeleton lines={8} />
            ) : null
          ) : (
            <LatestTransactions blocks={blocks} />
          )}
        </section>
      </div>
    </>
  );
};
