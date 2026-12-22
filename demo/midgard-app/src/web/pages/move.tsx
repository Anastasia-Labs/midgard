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
import { CARDANO_EXPLORER } from "../config.js";
import { progressOf } from "../progress.js";
import { nodeApi, useNow, useTiming } from "../queries.js";

const readMove = async (cardanoTxHash: string) => {
  const [deposit, withdrawal] = await Promise.all([
    nodeApi.deposit({ cardanoTxHash }),
    nodeApi.withdrawal({ cardanoTxHash }),
  ]);
  if (deposit === undefined && withdrawal === undefined) return null;
  const headerHash =
    deposit?.projectedHeaderHash ?? withdrawal?.headerHash ?? null;
  const block =
    headerHash === null ? undefined : await nodeApi.block(headerHash);
  const place = { headerHash, blockTime: block?.blockTime ?? null };
  return deposit === undefined
    ? ({ kind: "withdrawal", status: { ...withdrawal!, ...place } } as const)
    : ({ kind: "deposit", status: { ...deposit, ...place } } as const);
};

const Move = ({
  move,
  cardanoTxHash,
}: {
  readonly move: NonNullable<Awaited<ReturnType<typeof readMove>>>;
  readonly cardanoTxHash: string;
}) => {
  const now = useNow();
  const { inclusionTime, headerHash } = move.status;
  const time = inclusionTime === null ? now : Date.parse(inclusionTime);
  const event = {
    at: time,
    lovelace: "0",
    eventId: move.status.eventId,
    l1TxHash: cardanoTxHash,
    inclusionTime: time,
  };
  const { headline, stages } = progressOf(
    move.kind === "deposit"
      ? { ...event, kind: "deposit" }
      : { ...event, kind: "withdrawal", coin: "" },
    move,
    now,
    useTiming(),
  );
  return (
    <section className="panel split">
      <dl className="facts">
        <div>
          <dt>Status</dt>
          <dd>{headline}</dd>
        </div>
        {headerHash === null ? null : (
          <div>
            <dt>Midgard block</dt>
            <dd>
              <Code
                text={headerHash}
                label="Block"
                href={`/block/${headerHash}`}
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
