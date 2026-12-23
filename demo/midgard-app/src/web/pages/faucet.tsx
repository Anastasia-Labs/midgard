import { type FormEvent, useState } from "react";

import { type FaucetGrant } from "../../shared/api.js";
import { appApi } from "../app-api.js";
import { Icon } from "../components/icons.js";
import { Ada, Note, PageTitle, useAction } from "../components/ui.js";
import { CARDANO_EXPLORER, config, PUBLIC_FAUCET } from "../config.js";
import { formatAda } from "../format.js";

const CardanoFaucet = () => (
  <a href={PUBLIC_FAUCET} rel="noreferrer">
    Cardano's own faucet
  </a>
);

const Paid = ({ grant }: { readonly grant: FaucetGrant }) => (
  <>
    <Note tone="good">
      <p>
        <Ada lovelace={BigInt(grant.lovelace)} /> is on its way, usually within
        a minute.{" "}
        <a
          href={`${CARDANO_EXPLORER}/transaction/${grant.txHash}`}
          rel="noreferrer"
        >
          Follow it on Cardano
        </a>
      </p>
    </Note>
    <p>
      Once it arrives, move it to Midgard in{" "}
      <a href={config.walletUrl}>your wallet</a>.
    </p>
  </>
);

const RequestForm = ({
  drip,
  onPaid,
}: {
  readonly drip: bigint;
  readonly onPaid: (grant: FaucetGrant) => void;
}) => {
  const { busy, error, run } = useAction();
  const [address, setAddress] = useState("");
  const submit = (event: FormEvent) => {
    event.preventDefault();
    void run(async () => onPaid(await appApi.faucet(address.trim())));
  };
  return (
    <form className="form" onSubmit={submit}>
      <label className="field">
        <span>Your Cardano address</span>
        <input
          value={address}
          onChange={(event) => setAddress(event.target.value)}
          placeholder="addr_test1…"
          autoComplete="off"
          autoCapitalize="off"
          spellCheck={false}
          required
        />
      </label>
      <button type="submit" className="button button-midgard" disabled={busy}>
        <Icon name="drop" />
        {busy ? "Sending test ADA…" : `Get ${formatAda(drip)} test ADA`}
      </button>
      {error === undefined ? null : (
        <Note tone="danger">
          <p>
            {error} <CardanoFaucet /> also gives test ADA.
          </p>
        </Note>
      )}
    </form>
  );
};

export const FaucetPage = () => {
  const [grant, setGrant] = useState<FaucetGrant | null>(null);
  return (
    <div className="prose">
      <PageTitle title="Free test ADA">
        <p className="lead">
          Test ADA has no value. It pays for trying things out on Cardano's
          Preprod network and on Midgard.
        </p>
      </PageTitle>
      <section className="panel">
        {config.faucet === null ? (
          <p>
            Get it from <CardanoFaucet />. Choose the Preprod network there.
          </p>
        ) : grant === null ? (
          <RequestForm
            drip={BigInt(config.faucet.dripLovelace)}
            onPaid={setGrant}
          />
        ) : (
          <Paid grant={grant} />
        )}
      </section>
      <p className="fine">
        No address yet? <a href={config.walletUrl}>Open the wallet</a> to make
        one, then copy it from there. Each address and each home network can ask
        once a day.
      </p>
    </div>
  );
};
