import { Roots } from "../components/roots.js";
import { Strata } from "../components/strata.js";
import {
  Empty,
  LoadError,
  PageTitle,
  SendFee,
  Skeleton,
  Wait,
} from "../components/ui.js";
import { config, FAUCET } from "../config.js";
import { useLatestBlocks, useLatestTransactions } from "../queries.js";

const LiveGround = () => {
  const { data, error, refetch } = useLatestBlocks();
  const waiting = useLatestTransactions().data?.filter(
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
      ) : data.length === 0 ? (
        <Empty title="No blocks yet">
          <p>The first one appears with the first deposit.</p>
        </Empty>
      ) : (
        <Strata waiting={waiting} blocks={data.slice(0, 7)} />
      )}
      <p className="live-foot">
        <span>Deeper is safer: each block settles into Cardano.</span>
        <a href={config.explorerUrl}>Open the explorer</a>
      </p>
    </section>
  );
};

export const HomePage = () => (
  <>
    <div className="welcome">
      <PageTitle title="Cardano funds, sent in about a second">
        <p className="lead">
          Midgard is a faster network that keeps its records on Cardano. Move
          test ADA over, send it to a friend, and move it back.
        </p>
        <div className="row">
          <a className="button button-midgard" href={config.walletUrl}>
            Open the wallet
          </a>
          <a className="button-quiet" href={FAUCET}>
            Get test ADA
          </a>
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
          <dd>
            It costs about <SendFee />, and they can spend it at once.
          </dd>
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
