/** A deposit or withdrawal, found by its Cardano transaction. */
import { useQuery } from "@tanstack/react-query";

import { Icon } from "../components/icons.js";
import { Stages } from "../components/stages.js";
import {
  Code,
  Empty,
  LoadError,
  PageTitle,
  Skeleton,
} from "../components/ui.js";
import { CARDANO_EXPLORER, config } from "../config.js";
import { progressOf } from "../progress.js";
import { nodeApi, useNow } from "../queries.js";

const readMove = async (cardanoTxHash: string) => {
  const [deposit, withdrawal] = await Promise.all([
    nodeApi.deposit({ cardanoTxHash }),
    nodeApi.withdrawal({ cardanoTxHash }),
  ]);
  if (deposit !== undefined)
    return {
      kind: "deposit",
      status: deposit,
      headerHash: deposit.projectedHeaderHash,
    } as const;
  if (withdrawal !== undefined)
    return {
      kind: "withdrawal",
      status: withdrawal,
      headerHash: withdrawal.headerHash,
    } as const;
  return null;
};

const Move = ({
  move,
  cardanoTxHash,
}: {
  readonly move: NonNullable<Awaited<ReturnType<typeof readMove>>>;
  readonly cardanoTxHash: string;
}) => {
  const now = useNow();
  const { inclusionTime } = move.status;
  const time = inclusionTime === null ? now : Date.parse(inclusionTime);
  const event = {
    at: time,
    lovelace: "0",
    eventId: move.status.eventId,
    l1TxHash: cardanoTxHash,
    inclusionTime: time,
    expiresAt: time,
  };
  const { headline, stages } = progressOf(
    move.kind === "deposit"
      ? { ...event, kind: "deposit" }
      : { ...event, kind: "withdrawal", coin: "", l1Address: "" },
    move,
    now,
    config.timing,
  );
  return (
    <section className="panel split">
      <dl className="facts">
        <div>
          <dt>Status</dt>
          <dd>{headline}</dd>
        </div>
        {move.headerHash === null ? null : (
          <div>
            <dt>Midgard block</dt>
            <dd>
              <Code
                text={move.headerHash}
                label="Block"
                href={`/block/${move.headerHash}`}
                copy
              />
            </dd>
          </div>
        )}
        <div>
          <dt>On Cardano</dt>
          <dd>
            <a
              href={`${CARDANO_EXPLORER}/transaction/${cardanoTxHash}`}
              rel="noreferrer"
            >
              See the transaction <Icon name="out" />
            </a>
          </dd>
        </div>
      </dl>
      <Stages stages={stages} />
    </section>
  );
};

export const MovePage = ({
  cardanoTxHash,
}: {
  readonly cardanoTxHash: string;
}) => {
  const { data, error, refetch } = useQuery({
    queryKey: ["move", cardanoTxHash],
    queryFn: () => readMove(cardanoTxHash),
    refetchInterval: 15_000,
  });
  return (
    <>
      <PageTitle
        title={
          data?.kind === "withdrawal"
            ? "Moved to Cardano"
            : data?.kind === "deposit"
              ? "Moved to Midgard"
              : "Move"
        }
      >
        <Code text={cardanoTxHash} label="Cardano transaction" full copy />
      </PageTitle>
      {data === undefined || data === null ? (
        <section className="panel">
          {data === null ? (
            <Empty title="No move with this Cardano transaction">
              <p>
                Check the hash. A new one appears a few minutes after Cardano
                records it.
              </p>
            </Empty>
          ) : error === null ? (
            <Skeleton lines={5} />
          ) : (
            <LoadError error={error} retry={refetch} />
          )}
        </section>
      ) : (
        <Move move={data} cardanoTxHash={cardanoTxHash} />
      )}
    </>
  );
};
