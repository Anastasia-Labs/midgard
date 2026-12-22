import { type ReactNode } from "react";
import { Link } from "wouter";

import { describeContents } from "../components/strata.js";
import {
  Code,
  Empty,
  LoadError,
  PageTitle,
  Skeleton,
  TimeAgo,
  Wait,
} from "../components/ui.js";
import { formatDuration, formatTime } from "../format.js";
import { type BlockSummary, type Readiness } from "../node-api.js";
import {
  useCardanoStatus,
  useLatestBlocks,
  useNow,
  useReadiness,
} from "../queries.js";

/** The producer speaks every few seconds; a minute of silence is an outage. */
const PRODUCER_SILENT_MS = 60_000;
/** Cardano makes a block about every 20 seconds, sometimes minutes apart. */
const CARDANO_LAG_MS = 10 * 60_000;

type Health = "good" | "slow" | "down" | "unknown";

const NAMES: Readonly<Record<Health, string>> = {
  good: "Working",
  slow: "Delayed",
  down: "Not working",
  unknown: "Checking",
};

const Check = ({
  name,
  health,
  children,
}: {
  readonly name: string;
  readonly health: Health;
  readonly children: ReactNode;
}) => (
  <li>
    <div>
      <h2>{name}</h2>
      <p>{children}</p>
    </div>
    <span className={`health health-${health}`}>{NAMES[health]}</span>
  </li>
);

/** The newest blocks, oldest on the left, as tall as what they hold. */
const BlockBars = ({
  blocks,
}: {
  readonly blocks: readonly BlockSummary[];
}) => {
  const tallest = Math.max(...blocks.map((block) => block.totalEventCount), 1);
  return (
    <ol className="bars">
      {blocks.toReversed().map((block) => (
        <li key={block.headerHash}>
          <Link
            href={`/block/${block.headerHash}`}
            className={`bar level-${block.headLevel}`}
            title={`${describeContents(block)}, ${formatTime(Date.parse(block.blockTime))}`}
            aria-label={`Block of ${formatTime(Date.parse(block.blockTime))}: ${describeContents(block)}`}
          >
            <span
              style={{
                height: `${Math.max(8, (block.totalEventCount / tallest) * 100).toString()}%`,
              }}
            />
          </Link>
        </li>
      ))}
    </ol>
  );
};

const lastWith = (
  blocks: readonly BlockSummary[] | undefined,
  count: "depositCount" | "withdrawalCount",
): BlockSummary | undefined => blocks?.find((block) => block[count] > 0);

const LastMove = ({
  block,
  nothing,
}: {
  readonly block: BlockSummary | undefined;
  readonly nothing: ReactNode;
}) =>
  block === undefined ? (
    nothing
  ) : (
    <>
      Last one processed <TimeAgo time={Date.parse(block.blockTime)} /> in block{" "}
      <Code
        text={block.headerHash}
        label="Block"
        href={`/block/${block.headerHash}`}
      />
    </>
  );

const sendingHealth = (
  readiness: Readiness | undefined,
  unreachable: boolean,
): Health => {
  if (unreachable) return "down";
  if (readiness === undefined) return "unknown";
  const silent = readiness.producerSilentMs;
  if (silent === undefined) return readiness.ready ? "good" : "slow";
  if (silent === null || silent > PRODUCER_SILENT_MS) return "down";
  return "good";
};

const VERDICTS: Readonly<
  Record<Health, { readonly title: string; readonly text: string }>
> = {
  good: {
    title: "Everything is working",
    text: "You can send, move funds in and move them out.",
  },
  slow: {
    title: "Working, with delays",
    text: "Balances and progress may lag. Funds are safe where they are.",
  },
  down: {
    title: "Something is not working",
    text: "See below which part. Funds are safe where they are, and moves already on Cardano continue once it is back.",
  },
  unknown: {
    title: "Checking the network",
    text: "This takes a moment.",
  },
};

const worst = (...parts: readonly Health[]): Health =>
  (["down", "unknown", "slow", "good"] as const).find((health) =>
    parts.includes(health),
  ) ?? "unknown";

export const StatusPage = () => {
  const readiness = useReadiness();
  const blocks = useLatestBlocks();
  const cardano = useCardanoStatus();
  const now = useNow();

  const unreachable = readiness.data === undefined && readiness.error !== null;
  const reading: Health = unreachable
    ? "down"
    : readiness.data === undefined
      ? "unknown"
      : readiness.data.ready
        ? "good"
        : "slow";
  const sending = sendingHealth(readiness.data, unreachable);
  const behindMs = cardano.data?.cardano.ok
    ? now - cardano.data.cardano.slotTime
    : undefined;
  const onCardano: Health =
    cardano.data === undefined
      ? cardano.error === null
        ? "unknown"
        : "down"
      : behindMs === undefined
        ? "down"
        : behindMs > CARDANO_LAG_MS
          ? "slow"
          : "good";
  const moving = worst(reading, sending, onCardano);
  const latest = blocks.data?.blocks[0];
  const verdict = worst(reading, sending, onCardano);

  return (
    <>
      <PageTitle title="Network status" />
      <section className={`verdict verdict-${verdict}`} role="status">
        <strong>{VERDICTS[verdict].title}</strong>
        <p>{VERDICTS[verdict].text}</p>
      </section>
      <ul className="panel checks">
        <Check name="Sending on Midgard" health={sending}>
          {sending === "good"
            ? "Transactions are accepted in about a second."
            : sending === "unknown"
              ? "Listening for the block producer."
              : "The block producer has not been heard. New transactions wait."}
        </Check>
        <Check name="Balances and explorer" health={reading}>
          {readiness.data?.ready === false
            ? "The public node is catching up with the network."
            : unreachable
              ? "The public node cannot be reached."
              : "The public node is up to date."}
        </Check>
        <Check name="Moving in" health={moving}>
          <LastMove
            block={lastWith(blocks.data?.blocks, "depositCount")}
            nothing={
              <>
                Nobody moved funds in lately. It takes about{" "}
                <Wait for="eventWaitMs" />.
              </>
            }
          />
        </Check>
        <Check name="Moving out" health={moving}>
          <LastMove
            block={lastWith(blocks.data?.blocks, "withdrawalCount")}
            nothing={
              <>
                Nobody moved funds out lately. It takes{" "}
                <Wait for="blockMaturityMs" />.
              </>
            }
          />
        </Check>
        <Check name="Connection to Cardano" health={onCardano}>
          {behindMs === undefined
            ? "This site cannot reach Cardano right now."
            : behindMs > CARDANO_LAG_MS
              ? `This site is ${formatDuration(behindMs)} behind Cardano.`
              : "Up to date with Cardano's Preprod network."}
        </Check>
      </ul>
      <section className="panel" aria-labelledby="recent-title">
        <div className="panel-head">
          <h2 id="recent-title">Recent blocks</h2>
          {latest === undefined ? null : (
            <span className="fine">
              Last one <TimeAgo time={Date.parse(latest.blockTime)} />
            </span>
          )}
        </div>
        {blocks.data === undefined ? (
          blocks.error === null ? (
            <Skeleton />
          ) : (
            <LoadError error={blocks.error} retry={blocks.refetch} />
          )
        ) : latest === undefined ? (
          <Empty title="No blocks yet">
            <p>The first one appears with the first deposit.</p>
          </Empty>
        ) : (
          <BlockBars blocks={blocks.data.blocks} />
        )}
        <p className="fine">
          Each bar is a block, as tall as what it holds. Midgard only makes one
          when there is something to put in it, so a quiet hour is normal.
        </p>
      </section>
      {readiness.data?.ready === false ? (
        <details className="more">
          <summary>Technical details</summary>
          <ul>
            {readiness.data.reasons.map((reason) => (
              <li key={reason}>
                <code>{reason}</code>
              </li>
            ))}
          </ul>
        </details>
      ) : null}
    </>
  );
};
