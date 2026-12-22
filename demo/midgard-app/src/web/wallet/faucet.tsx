import { useEffect, useState } from "react";

import { type FaucetGrant } from "../../shared/api.js";
import { appApi } from "../app-api.js";
import { Icon } from "../components/icons.js";
import { Ada, Note, useAction } from "../components/ui.js";
import { CARDANO_EXPLORER, config, PUBLIC_FAUCET } from "../config.js";
import { formatAda } from "../format.js";
import { type ConnectedWallet } from "../session.js";
import { describeError } from "../user-error.js";

/** By then the note about a payment has told its story. */
const NOTE_MS = 2 * 60_000;

/** Test ada, for free: from this site when it has a faucet, else Cardano's. */
export const Faucet = ({
  wallet,
  balance,
}: {
  readonly wallet: ConnectedWallet;
  readonly balance: bigint;
}) => {
  const { busy, error, run } = useAction();
  const [grant, setGrant] = useState<FaucetGrant | null>(null);
  const [lowest, setLowest] = useState(balance);
  // Moving funds out meanwhile must not hide that the payment arrived.
  if (balance < lowest) setLowest(balance);
  const [isOver, setIsOver] = useState(false);
  useEffect(() => {
    if (grant === null) return;
    const timer = setTimeout(() => setIsOver(true), NOTE_MS);
    return () => clearTimeout(timer);
  }, [grant]);
  if (grant !== null)
    return isOver || balance > lowest ? null : (
      <Note tone="good">
        <p>
          <Ada lovelace={BigInt(grant.lovelace)} /> is on its way to{" "}
          {wallet.name}, usually within a minute.{" "}
          <a
            href={`${CARDANO_EXPLORER}/transaction/${grant.txHash}`}
            rel="noreferrer"
          >
            Follow it on Cardano
          </a>
        </p>
      </Note>
    );
  return (
    <div className="faucet">
      {config.faucet === null ? (
        <a className="button-quiet" href={PUBLIC_FAUCET} rel="noreferrer">
          <Icon name="drop" />
          Get free test ADA
          <Icon name="out" />
        </a>
      ) : (
        <button
          type="button"
          className="button-quiet"
          disabled={busy}
          onClick={() =>
            void run(async () => {
              setLowest(balance);
              setGrant(await appApi.faucet({ address: wallet.address }));
            })
          }
        >
          <Icon name="drop" />
          {busy
            ? "Sending test ADA…"
            : `Get ${formatAda(BigInt(config.faucet.dripLovelace))} test ADA, free`}
        </button>
      )}
      {error === null ? null : (
        <Note tone="danger">
          <p>
            {describeError(error)}{" "}
            <a href={PUBLIC_FAUCET} rel="noreferrer">
              Cardano's own faucet
            </a>{" "}
            also gives test ADA.
          </p>
        </Note>
      )}
    </div>
  );
};
