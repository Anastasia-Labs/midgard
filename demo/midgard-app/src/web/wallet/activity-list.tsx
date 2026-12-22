import { useState } from "react";
import { Link } from "wouter";

import { type Activity, activityId } from "../activity.js";
import { Icon, type IconName } from "../components/icons.js";
import { Stages } from "../components/stages.js";
import {
  Ada,
  Code,
  Empty,
  LoadError,
  Skeleton,
  TimeAgo,
} from "../components/ui.js";
import { CARDANO_EXPLORER } from "../config.js";
import { shorten } from "../format.js";
import { type Progress, progressOf } from "../progress.js";
import { useNow, useTiming } from "../queries.js";
import { useActivity, useProgress } from "./funds.js";

const KINDS: Readonly<
  Record<
    Activity["kind"],
    {
      readonly title: string;
      readonly icon: IconName;
      readonly side: "midgard" | "cardano";
      readonly sign: "+" | "−";
    }
  >
> = {
  send: { title: "Sent", icon: "right", side: "midgard", sign: "−" },
  receipt: { title: "Received", icon: "down", side: "midgard", sign: "+" },
  deposit: {
    title: "Moved to Midgard",
    icon: "up",
    side: "midgard",
    sign: "+",
  },
  withdrawal: {
    title: "Moved to Cardano",
    icon: "down",
    side: "cardano",
    sign: "−",
  },
  "prepared-withdrawal": {
    title: "Set aside for Cardano",
    icon: "down",
    side: "cardano",
    sign: "−",
  },
};

const Links = ({ item }: { readonly item: Activity }) => (
  <dl className="facts">
    {item.kind === "send" ? (
      <>
        <div>
          <dt>To</dt>
          <dd>
            <Code
              text={item.to}
              label="Recipient"
              href={`/address/${item.to}`}
              copy
            />
          </dd>
        </div>
        <div>
          <dt>Network fee</dt>
          <dd>
            <Ada lovelace={BigInt(item.fee)} />
          </dd>
        </div>
      </>
    ) : null}
    {"txHash" in item ? (
      <div>
        <dt>Transaction</dt>
        <dd>
          <Code
            text={item.txHash}
            label="Transaction"
            href={`/tx/${item.txHash}`}
            copy
          />
        </dd>
      </div>
    ) : item.l1TxHash === null ? null : (
      <div>
        <dt>Cardano transaction</dt>
        <dd>
          <a
            className="code"
            href={`${CARDANO_EXPLORER}/transaction/${item.l1TxHash}`}
            rel="noreferrer"
          >
            {shorten(item.l1TxHash)}
            <Icon name="out" />
          </a>
        </dd>
      </div>
    )}
  </dl>
);

const Row = ({
  address,
  item,
  progress,
}: {
  readonly address: string;
  readonly item: Activity;
  readonly progress: Progress;
}) => {
  const { icon, side, sign, ...kind } = KINDS[item.kind];
  const toSelf = item.kind === "send" && item.to === address;
  // Once Midgard accepted a payment it can be spent; the rest only settles it.
  const arrived =
    (item.kind === "send" || item.kind === "receipt") &&
    progress.stages[0]?.state === "done";
  const state = progress.outcome ?? (arrived ? "done" : "moving");
  return (
    <li>
      <details className="activity-row">
        <summary>
          <span className={`activity-icon side-${side}`}>
            <Icon name={icon} />
          </span>
          <span className="activity-title">
            <strong>{toSelf ? "Sent to yourself" : kind.title}</strong>
            <span className={`activity-state state-${state}`}>
              {progress.headline}
            </span>
          </span>
          <span className="activity-amount">
            <span>
              {toSelf ? "" : sign}
              <Ada lovelace={BigInt(item.lovelace)} />
            </span>
            <small>
              {item.tokens ? "With tokens, " : ""}
              <TimeAgo time={item.at} />
            </small>
          </span>
        </summary>
        <div className="activity-detail">
          {progress.stages.length === 0 ? null : (
            <Stages stages={progress.stages} />
          )}
          <Links item={item} />
        </div>
      </details>
    </li>
  );
};

type Entry = ReturnType<typeof useActivity>["items"][number];

const ListedRow = ({
  address,
  entry: { item, observation },
}: {
  readonly address: string;
  readonly entry: Extract<Entry, { readonly observation: unknown }>;
}) => (
  <Row
    address={address}
    item={item}
    progress={progressOf(item, observation, useNow(), useTiming())}
  />
);

const AskedRow = ({
  address,
  item,
}: {
  readonly address: string;
  readonly item: Activity;
}) => (
  <Row address={address} item={item} progress={useProgress(address, item)} />
);

const FIRST = 8;

/** Only a row that is on screen asks how far it got. */
const isUnsettled = (entry: Entry): boolean =>
  !("observation" in entry) && entry.item.failed === undefined;

/** Everything unsettled, then the newest of the rest, eight in all. */
const firstOf = (items: readonly Entry[]): readonly Entry[] => {
  let room = FIRST - items.filter(isUnsettled).length;
  return items.filter((entry) => isUnsettled(entry) || room-- > 0);
};

export const ActivityList = ({
  address,
}: {
  readonly address: string | null;
}) => {
  const { items, loaded, error, refetch } = useActivity(address);
  const [all, setAll] = useState(false);
  const shown = all ? items : firstOf(items);
  return (
    <section className="panel" aria-labelledby="activity-title">
      <div className="panel-head">
        <h2 id="activity-title">Activity</h2>
        {address === null ? null : (
          <Link href={`/address/${address}`}>See this account in Explorer</Link>
        )}
      </div>
      {address !== null && !loaded ? (
        error === null ? (
          <Skeleton />
        ) : (
          <LoadError error={error} retry={refetch} />
        )
      ) : null}
      {items.length === 0 && (address === null || loaded) ? (
        <Empty title="Nothing yet">
          <p>Move some funds to Midgard and follow them here, step by step.</p>
        </Empty>
      ) : (
        <>
          <ul className="activity">
            {shown.map((entry) =>
              "observation" in entry ? (
                <ListedRow
                  key={activityId(entry.item)}
                  address={address!}
                  entry={entry}
                />
              ) : (
                <AskedRow
                  key={activityId(entry.item)}
                  address={address!}
                  item={entry.item}
                />
              ),
            )}
          </ul>
          {items.length > shown.length ? (
            <button
              type="button"
              className="button-quiet"
              onClick={() => setAll(true)}
            >
              Show the latest {items.length}
            </button>
          ) : null}
        </>
      )}
    </section>
  );
};
