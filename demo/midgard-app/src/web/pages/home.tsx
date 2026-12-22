import { lazy, Suspense } from "react";
import { Link } from "wouter";

import { Roots } from "../components/roots.js";
import { Strata } from "../components/strata.js";
import {
  Empty,
  LoadError,
  PageTitle,
  Skeleton,
  Wait,
} from "../components/ui.js";
import { useLatestBlocks, useTransactions } from "../queries.js";
import { useSession } from "../session.js";
import { useDoors } from "../wallet/doors.js";

const WalletPage = lazy(async () => ({
  default: (await import("./wallet-page.js")).WalletPage,
}));

const LiveGround = () => {
  const { data, error, refetch } = useLatestBlocks();
  const waiting = useTransactions().data?.pages[0]?.txs.filter(
    ({ headLevel }) => headLevel === "soft",
  );
  return (
    <section className="live" aria-labelledby="live-title">
      <div className="live-above">
        <h2 id="live-title">Midgard, right now</h2>
      </div>
      {data === undefined ? (
        error === null ? (
          <Skeleton lines={6} />
        ) : (
          <LoadError error={error} retry={refetch} />
        )
      ) : data.blocks.length === 0 ? (
        <Empty title="No blocks yet">
          <p>The first one appears with the first deposit.</p>
        </Empty>
      ) : (
        <Strata
          waiting={waiting?.slice(0, 3)}
          blocks={data.blocks.slice(0, 7)}
        />
      )}
      <p className="live-foot">
        <span>Deeper is safer: each block settles into Cardano.</span>
        <Link href="/explorer">Open the explorer</Link>
      </p>
    </section>
  );
};

const Welcome = () => {
  const { restoring } = useSession();
  const { connect } = useDoors();
  return (
    <>
      <div className="welcome">
        <PageTitle title="Cardano funds, sent in about a second">
          <p className="lead">
            Midgard is a faster network that keeps its records on Cardano. Move
            test ADA over, send it to a friend, and move it back.
          </p>
          <div className="row">
            <button
              type="button"
              className="button button-midgard"
              disabled={restoring}
              onClick={connect}
            >
              {restoring ? "Connecting your wallet" : "Connect wallet"}
            </button>
            <Link className="button-quiet" href="/about">
              How it works
            </Link>
          </div>
        </PageTitle>
        <LiveGround />
      </div>
      <section className="earth" aria-label="How long things take">
        <Roots />
        <dl className="paces">
          <div>
            <dt>Move in</dt>
            <dd>
              About <Wait for="eventWaitMs" />
            </dd>
            <dd>Cardano records it, then Midgard credits you.</dd>
          </div>
          <div>
            <dt>Send</dt>
            <dd>About a second</dd>
            <dd>No wallet popup, and they can spend it at once.</dd>
          </div>
          <div>
            <dt>Move out</dt>
            <dd>
              <Wait for="blockMaturityMs" />
            </dd>
            <dd>Time for anyone to check before Cardano pays.</dd>
          </div>
        </dl>
      </section>
    </>
  );
};

export const HomePage = () => {
  const { wallet } = useSession();
  return wallet === null ? (
    <Welcome />
  ) : (
    <Suspense fallback={<Skeleton lines={8} />}>
      <WalletPage wallet={wallet} />
    </Suspense>
  );
};
