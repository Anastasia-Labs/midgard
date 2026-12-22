import { More } from "../components/more.js";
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
import { formatTime } from "../format.js";
import { type BlockSummary } from "../node-api.js";
import { finalAt } from "../progress.js";
import { nodeApi, usePages, useTiming } from "../queries.js";

const BlockFacts = ({ block }: { readonly block: BlockSummary }) => {
  const time = Date.parse(block.blockTime);
  const final = finalAt(block.blockTime, useTiming());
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
          {formatTime(time)} (<TimeAgo time={time} />)
        </dd>
      </div>
      <div>
        <dt>Holds</dt>
        <dd>{describeContents(block)}</dd>
      </div>
      {final === undefined ||
      block.headLevel === "merged" ||
      block.headLevel === "final" ? null : (
        <div>
          <dt>Final from</dt>
          <dd>About {formatTime(final)}</dd>
        </div>
      )}
    </dl>
  );
};

export const BlockPage = ({ headerHash }: { readonly headerHash: string }) => {
  const pages = usePages(
    ["block", headerHash],
    async (cursor) => {
      const block = await nodeApi.block(headerHash, cursor);
      return { block, nextCursor: block?.nextCursor ?? null };
    },
    30_000,
  );
  const block = pages.data?.pages[0]?.block;
  const hashes = pages.data?.pages.flatMap((page) => page.block?.hashes ?? []);
  return (
    <>
      <PageTitle title="Block">
        <Code text={headerHash} label="Block hash" full copy />
      </PageTitle>
      <section className="panel">
        {block !== undefined ? (
          <BlockFacts block={block} />
        ) : pages.data !== undefined ? (
          <Empty title="Midgard has no block with this hash">
            <p>
              Check the hash. A block that was removed before it became final is
              not listed either.
            </p>
          </Empty>
        ) : pages.error === null ? (
          <Skeleton lines={5} />
        ) : (
          <LoadError error={pages.error} retry={pages.refetch} />
        )}
      </section>
      {block === undefined || hashes === undefined ? null : (
        <section className="panel" aria-labelledby="block-transactions">
          <div className="panel-head">
            <h2 id="block-transactions">Transactions</h2>
          </div>
          {hashes.length === 0 ? (
            <Empty title="No transactions in this block">
              <p>It only moves funds between Cardano and Midgard.</p>
            </Empty>
          ) : (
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
          )}
          <More pages={pages}>More transactions</More>
        </section>
      )}
    </>
  );
};
