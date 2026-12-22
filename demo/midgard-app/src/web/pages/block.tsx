import { useInfiniteQuery } from "@tanstack/react-query";

import { describeContents } from "../components/strata.js";
import {
  Code,
  Empty,
  Level,
  LEVELS,
  LoadError,
  PageTitle,
  Skeleton,
  TimeAgo,
} from "../components/ui.js";
import { config } from "../config.js";
import { formatTime } from "../format.js";
import { type BlockSummary } from "../node-api.js";
import { nodeApi, useBlock } from "../queries.js";

const Transactions = ({ headerHash }: { readonly headerHash: string }) => {
  const query = useInfiniteQuery({
    queryKey: ["block-transactions", headerHash],
    queryFn: ({ pageParam }) =>
      nodeApi.blockTransactions(headerHash, pageParam),
    initialPageParam: undefined as string | undefined,
    getNextPageParam: (page) => page?.nextCursor ?? undefined,
  });
  const hashes = query.data?.pages.flatMap((page) => page?.hashes ?? []);
  if (hashes === undefined)
    return query.error === null ? (
      <Skeleton />
    ) : (
      <LoadError error={query.error} retry={query.refetch} />
    );
  if (hashes.length === 0)
    return (
      <Empty title="No Midgard transactions in this block">
        <p>
          It holds deposits or withdrawals only, or its details are archived.
        </p>
      </Empty>
    );
  return (
    <>
      <ul className="rows">
        {hashes.map((txHash) => (
          <li key={txHash}>
            <Code
              text={txHash}
              label="Transaction"
              href={`/tx/${txHash}`}
              full
            />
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

const BlockFacts = ({ block }: { readonly block: BlockSummary }) => {
  const end = Date.parse(block.blockEndTime);
  return (
    <dl className="facts">
      <div>
        <dt>Status</dt>
        <dd>
          <Level level={block.headLevel} />
          <span className="meaning">{LEVELS[block.headLevel].meaning}</span>
        </dd>
      </div>
      <div>
        <dt>Time</dt>
        <dd>
          {formatTime(end)} (<TimeAgo time={end} />)
        </dd>
      </div>
      <div>
        <dt>Holds</dt>
        <dd>{describeContents(block)}</dd>
      </div>
      {block.headLevel === "merged" || block.headLevel === "final" ? null : (
        <div>
          <dt>Final from</dt>
          <dd>About {formatTime(end + config.timing.blockMaturityMs)}</dd>
        </div>
      )}
    </dl>
  );
};

export const BlockPage = ({ headerHash }: { readonly headerHash: string }) => {
  const { data: block, error, refetch } = useBlock(headerHash);
  return (
    <>
      <PageTitle title="Block">
        <Code text={headerHash} label="Block hash" full copy />
      </PageTitle>
      <section className="panel">
        {block === undefined ? (
          error === null ? (
            <Skeleton lines={5} />
          ) : (
            <LoadError error={error} retry={refetch} />
          )
        ) : block === null ? (
          <Empty title="This block is not in the recent list">
            <p>Check the hash, or wait a moment if the block is brand new.</p>
          </Empty>
        ) : (
          <BlockFacts block={block} />
        )}
      </section>
      <section className="panel" aria-labelledby="block-transactions">
        <div className="panel-head">
          <h2 id="block-transactions">Transactions</h2>
        </div>
        <Transactions headerHash={headerHash} />
      </section>
    </>
  );
};
