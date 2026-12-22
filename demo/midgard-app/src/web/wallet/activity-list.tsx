import { useState } from "react";
import { Link } from "wouter";

import { type Activity, activityId, useActivity } from "../activity.js";
import { Icon, type IconName } from "../components/icons.js";
import { Stages } from "../components/stages.js";
import { Ada, Code, Empty, TimeAgo } from "../components/ui.js";
import { CARDANO_EXPLORER } from "../config.js";
import { useProgress } from "./funds.js";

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
    ) : (
      <div>
        <dt>Cardano transaction</dt>
        <dd>
          <a
            className="code"
            href={`${CARDANO_EXPLORER}/transaction/${item.l1TxHash}`}
            rel="noreferrer"
          >
            {item.l1TxHash.slice(0, 8)}…{item.l1TxHash.slice(-6)}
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
}: {
  readonly address: string;
  readonly item: Activity;
}) => {
  const progress = useProgress(address, item);
  const { title, icon, side, sign } = KINDS[item.kind];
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
            <strong>{title}</strong>
            <span className={`activity-state state-${state}`}>
              {progress.headline}
            </span>
          </span>
          <span className="activity-amount">
            <span>
              {sign}
              <Ada lovelace={BigInt(item.lovelace)} />
            </span>
            <small>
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

const FIRST = 8;

export const ActivityList = ({
  address,
}: {
  readonly address: string | null;
}) => {
  const items = useActivity(address);
  const [all, setAll] = useState(false);
  return (
    <section className="panel" aria-labelledby="activity-title">
      <div className="panel-head">
        <h2 id="activity-title">Activity</h2>
        {address === null ? null : (
          <Link href={`/address/${address}`}>See this account in Explorer</Link>
        )}
      </div>
      {address === null || items.length === 0 ? (
        <Empty title="Nothing yet">
          <p>Move some funds to Midgard and follow them here, step by step.</p>
        </Empty>
      ) : (
        <>
          <ul className="activity">
            {(all ? items : items.slice(0, FIRST)).map((item) => (
              <Row key={activityId(item)} address={address} item={item} />
            ))}
          </ul>
          {items.length > FIRST && !all ? (
            <button
              type="button"
              className="button-quiet"
              onClick={() => setAll(true)}
            >
              Show all {items.length}
            </button>
          ) : null}
        </>
      )}
    </section>
  );
};
