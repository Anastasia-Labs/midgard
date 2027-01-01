/**
 * Recent blocks as ground: accepted ones above the horizon, then deeper and
 * more settled in Cardano with every line.
 */
import { explorerLink } from "../config.js";
import { formatAgo, shorten } from "../format.js";
import { type BlockSummary, type ListedTransaction } from "../node-api.js";
import { useNow } from "../queries.js";
import { Level } from "./ui.js";

/** "3 transactions, 1 deposit"; a block is only made when it holds something. */
export const describeContents = (block: BlockSummary): string =>
  (
    [
      [block.l2TransactionCount + block.forcedTransactionCount, "transaction"],
      [block.depositCount, "deposit"],
      [block.withdrawalCount, "withdrawal"],
    ] as const
  )
    .filter(([count]) => count > 0)
    .map(
      ([count, name]) => `${count.toString()} ${name}${count === 1 ? "" : "s"}`,
    )
    .join(", ") || "Empty";

export const Strata = ({
  waiting = [],
  blocks,
}: {
  /** Accepted transactions no block holds yet. */
  readonly waiting?: readonly ListedTransaction[];
  readonly blocks: readonly BlockSummary[];
}) => {
  const now = useNow();
  return (
    <ol className="strata">
      {waiting.map(({ txId, headLevel }) => (
        <li key={txId} data-level={headLevel}>
          <a href={explorerLink("transaction", txId)}>
            <span className="strata-contents">Transaction</span>
            <Level level={headLevel} />
            <span className="strata-hash">{shorten(txId)}</span>
            <span className="strata-age">In the next block</span>
          </a>
        </li>
      ))}
      {blocks.map((block) => (
        <li key={block.headerHash} data-level={block.headLevel}>
          <a href={explorerLink("block", block.headerHash)}>
            <span className="strata-contents">{describeContents(block)}</span>
            <Level level={block.headLevel} />
            <span className="strata-hash">
              <span className="sr-only">Block </span>
              {shorten(block.headerHash)}
            </span>
            <span className="strata-age">
              {formatAgo(Date.parse(block.blockTime), now)}
            </span>
          </a>
        </li>
      ))}
    </ol>
  );
};
