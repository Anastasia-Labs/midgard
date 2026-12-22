import { activityId, type Listed } from "../activity.js";
import { More } from "../components/more.js";
import {
  Ada,
  Code,
  Level,
  LoadError,
  PageTitle,
  Skeleton,
  TimeAgo,
} from "../components/ui.js";
import {
  type HistoryPage,
  readDeposits,
  readTransactions,
  readWithdrawals,
} from "../history.js";
import { progressOf } from "../progress.js";
import { useMidgardCoins, useNow, usePages, useTiming } from "../queries.js";

const Row = ({
  address,
  entry: { item, observation },
}: {
  readonly address: string;
  readonly entry: Listed;
}) => {
  const level =
    observation?.kind === "transaction"
      ? observation.status?.headLevel
      : undefined;
  const { headline, outcome } = progressOf(
    item,
    observation,
    useNow(),
    useTiming(),
  );
  const [hash, label, href] =
    "txHash" in item
      ? [item.txHash, "Transaction", `/tx/${item.txHash}`]
      : [item.l1TxHash, "Cardano transaction", `/move/${item.l1TxHash ?? ""}`];
  const toSelf = item.kind === "send" && item.to === address;
  const incoming = item.kind === "receipt" || item.kind === "deposit";
  return (
    <li>
      <span className="row-name">
        {hash === null ? (
          "From long ago"
        ) : (
          <Code text={hash} label={label} href={href} />
        )}
        {level !== undefined ? (
          <Level level={level} />
        ) : (
          <span className={`activity-state state-${outcome ?? "moving"}`}>
            {headline}
          </span>
        )}
      </span>
      <span className="row-value">
        <span>
          {toSelf ? "" : incoming ? "+" : "−"}
          <Ada lovelace={BigInt(item.lovelace)} />
        </span>
        <small>
          {"txHash" in item
            ? toSelf
              ? "Sent to itself, "
              : incoming
                ? "Received, "
                : "Sent, "
            : ""}
          <TimeAgo time={item.at} />
        </small>
      </span>
    </li>
  );
};

/** One of the address's lists. */
const History = ({
  id,
  title,
  address,
  read,
  nothing,
}: {
  readonly id: string;
  readonly title: string;
  readonly address: string;
  readonly read: (address: string, cursor?: string) => Promise<HistoryPage>;
  readonly nothing: string;
}) => {
  const pages = usePages(
    ["address", id, address],
    (cursor) => read(address, cursor),
    15_000,
  );
  const rows = pages.data?.pages.flatMap((page) => page.rows);
  return (
    <section className="panel" aria-labelledby={id}>
      <div className="panel-head">
        <h2 id={id}>{title}</h2>
      </div>
      {rows === undefined ? (
        pages.error === null ? (
          <Skeleton />
        ) : (
          <LoadError error={pages.error} retry={pages.refetch} />
        )
      ) : rows.length === 0 ? (
        <p className="fine">{nothing}</p>
      ) : (
        <>
          <ul className="rows">
            {rows.map((entry) => (
              <Row
                key={activityId(entry.item)}
                address={address}
                entry={entry}
              />
            ))}
          </ul>
          <More pages={pages}>Older ones</More>
        </>
      )}
    </section>
  );
};

const Balance = ({ address }: { readonly address: string }) => {
  const { data, error, refetch } = useMidgardCoins(address);
  const total = data?.reduce((sum, coin) => sum + coin.lovelace, 0n);
  const withTokens = data?.filter((coin) => !coin.plain).length ?? 0;
  return (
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
  );
};

export const AddressPage = ({ address }: { readonly address: string }) => (
  <>
    <PageTitle title="Address">
      <Code text={address} label="Address" full copy />
    </PageTitle>
    <Balance address={address} />
    <div className="flows">
      <History
        id="moved-in"
        title="Moved in from Cardano"
        address={address}
        read={readDeposits}
        nothing="Nothing moved in."
      />
      <History
        id="moved-out"
        title="Moved out to Cardano"
        address={address}
        read={readWithdrawals}
        nothing="Nothing moved out."
      />
    </div>
    <History
      id="transactions"
      title="Transactions"
      address={address}
      read={readTransactions}
      nothing="None yet. A new one is listed once a block holds it."
    />
  </>
);
