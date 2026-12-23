import { type ReactNode } from "react";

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
import { explorerLink } from "../config.js";
import { formatDuration, formatTime } from "../format.js";
import { type BlockSummary } from "../node-api.js";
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
          <a
            href={explorerLink("block", block.headerHash)}
            className={`bar level-${block.headLevel}`}
            title={`${describeContents(block)}, ${formatTime(Date.parse(block.blockTime))}`}
            aria-label={`Block of ${formatTime(Date.parse(block.blockTime))}: ${describeContents(block)}`}
          >
            <span
              style={{
                height: `${Math.max(8, (block.totalEventCount / tallest) * 100).toString()}%`,
              }}
            />
          </a>
        </li>
      ))}
    </ol>
  );
};

const LastMove = ({
  blocks,
  count,
  nothing,
}: {
  /** Undefined until the node answered. */
  readonly blocks: readonly BlockSummary[] | undefined;
  readonly count: "depositCount" | "withdrawalCount";
  readonly nothing: ReactNode;
}) => {
  const block = blocks?.find((entry) => entry[count] > 0);
  if (blocks === undefined) return "Looking for the last one.";
  if (block === undefined) return nothing;
  return (
    <>
      Last one processed <TimeAgo time={Date.parse(block.blockTime)} /> in block{" "}
      <Code
        text={block.headerHash}
        label="Block"
        href={explorerLink("block", block.headerHash)}
      />
    </>
  );
};

/** The latest poll failed, so an older answer says nothing about now. */
const isFailing = ({
  dataUpdatedAt,
  errorUpdatedAt,
}: {
  readonly dataUpdatedAt: number;
  readonly errorUpdatedAt: number;
}): boolean => errorUpdatedAt > dataUpdatedAt;

type Texts = Readonly<Record<Health, string>>;

const SENDING: Texts = {
  good: "Transactions are accepted in about a second.",
  slow: "The public node is catching up, so new transactions can take longer.",
  down: "New transactions wait: the block producer cannot be heard.",
  unknown: "Listening for the block producer.",
};
const READING: Texts = {
  good: "The public node is up to date.",
  slow: "The public node is catching up with the network.",
  down: "The public node cannot be reached.",
  unknown: "Asking the public node.",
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

  const { data } = readiness;
  const reading: Health = isFailing(readiness)
    ? "down"
    : data === undefined
      ? "unknown"
      : data.ready
        ? "good"
        : "slow";
  // A node that does not listen for the producer reports no silence.
  const silentMs = data?.producerSilentMs;
  const sending: Health =
    silentMs === undefined || reading === "down"
      ? reading
      : silentMs === null || silentMs > PRODUCER_SILENT_MS
        ? "down"
        : "good";
  const seen = isFailing(cardano)
    ? { ok: false as const }
    : cardano.data?.cardano;
  const behindMs = seen?.ok ? now - seen.slotTime : 0;
  const onCardano: Health =
    seen === undefined
      ? "unknown"
      : !seen.ok
        ? "down"
        : behindMs > CARDANO_LAG_MS
          ? "slow"
          : "good";
  // A move needs every part, so the parts together are also how moves fare.
  const overall = worst(reading, sending, onCardano);
  const recent = blocks.data;
  const latest = recent?.[0];

  return (
    <>
      <PageTitle title="Network status" />
      <section className={`verdict verdict-${overall}`} role="status">
        <strong>{VERDICTS[overall].title}</strong>
        <p>{VERDICTS[overall].text}</p>
      </section>
      <ul className="panel checks">
        <Check name="Sending on Midgard" health={sending}>
          {SENDING[sending]}
        </Check>
        <Check name="Reading the network" health={reading}>
          {READING[reading]}
        </Check>
        <Check name="Moving in" health={overall}>
          <LastMove
            blocks={recent}
            count="depositCount"
            nothing={
              <>
                Nobody moved funds in lately. It takes about{" "}
                <Wait for="eventWaitMs" />.
              </>
            }
          />
        </Check>
        <Check name="Moving out" health={overall}>
          <LastMove
            blocks={recent}
            count="withdrawalCount"
            nothing={
              <>
                Nobody moved funds out lately. It takes{" "}
                <Wait for="blockMaturityMs" />.
              </>
            }
          />
        </Check>
        <Check name="Connection to Cardano" health={onCardano}>
          {
            {
              good: "Up to date with Cardano's Preprod network.",
              slow: `This site is ${formatDuration(behindMs)} behind Cardano.`,
              down: "This site cannot reach Cardano right now.",
              unknown: "Asking Cardano.",
            }[onCardano]
          }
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
        {recent === undefined ? (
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
          <BlockBars blocks={recent} />
        )}
        <p className="fine">
          Each bar is a block, as tall as what it holds. Midgard only makes one
          when there is something to put in it, so a quiet hour is normal.
        </p>
      </section>
      {reading === "slow" ? (
        <details className="more">
          <summary>Technical details</summary>
          <ul>
            {data?.reasons.map((reason) => (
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
